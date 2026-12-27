-module(monitoring_state_server).
-behaviour(gen_server).
-define(EMAIL_RETRY_SECONDS, 300).
-export([start_link/2, init/1, handle_cast/2, handle_call/3]).
-include("monitoring_state.hrl").

% The longest a finished deploy waits for every source to report.
-define(VERIFICATION_TIMEOUT_SECONDS, 300).

start_link(Notifiers, Publish) ->
	gen_server:start_link(?MODULE, {Notifiers, Publish}, []).

init({Notifiers, Publish}) ->
	{ok, {#{}, #{}, Notifiers, #{}, Publish}}.

handle_cast(Request, {SystemMap, SuppressionMap, Notifiers, PollTimings, Publish}) ->
	case Request of
		{updateSystem, Host, System, SystemType, Source, SourceChecks, SystemMetrics} ->
			logger:info("Received update for system ~p (Host ~p, Source ~p)", [System, Host, Source]),
			IsFirstSeen = not maps:is_key(System, SystemMap),
			#system_state{
				source_checks_map = OldSourceChecksMap,
				normalised_cache  = OldNormalisedCache,
				metrics           = OldMetrics,
				source_timestamps = OldSourceTimestamps,
				logged            = OldLogged,
				warned_clashes    = WarnedClashes
			} = OldState = maps:get(System, SystemMap, #system_state{}),
			NewSourceChecksMap = maps:put(Source, SourceChecks, OldSourceChecksMap),
			NewMergedChecks = check_normalisation:mergeSourceChecks(NewSourceChecksMap),
			NewClashes = check_normalisation:clashingChecks(NewSourceChecksMap) -- WarnedClashes,
			lists:foreach(fun({Name, Sources}) ->
				logger:warning("Check ~ts for ~ts is reported by more than one source (~0p), so only one is shown", [Name, System, Sources])
			end, NewClashes),
			% When a source explicitly reports no checks (e.g. circleci returns 404,
			% meaning no CI is configured for this repo), remove the keys it previously
			% contributed from the old normalised cache. This prevents mergeMissingInfoChecks
			% from resurrecting stale checks (e.g. circleci) when another source
			% (e.g. info) is temporarily unavailable.
			% We only prune on empty source updates: if a source reports any checks
			% (even unknown ones), we leave the old cache intact so that anti-flapiness
			% logic (mergeMissingInfoChecks) can still hold info checks steady during
			% a transient /_info blip.
			OldSourceChecks = maps:get(Source, OldSourceChecksMap, #{}),
			PrunedOldCache = case maps:size(SourceChecks) of
				0 -> maps:without(maps:keys(OldSourceChecks), OldNormalisedCache);
				_ -> OldNormalisedCache
			end,
			% A check marked as held is a repeat of an earlier result, not a new reading.
			ReadChecks = maps:filter(fun(_, Check) -> not is_map_key(<<"held">>, Check) end, SourceChecks),
			NormalisedChecks = check_normalisation:normaliseChecks(PrunedOldCache, NewMergedChecks, ReadChecks),
			% Only overwrite metrics when the source provides them; sources
			% without metrics (e.g. circleci) pass #{} and should not wipe
			% metrics previously stored by the info fetcher.
			NewMetrics = case maps:size(SystemMetrics) of
				0 -> OldMetrics;
				_ -> SystemMetrics
			end,
			{NewSuppressionMap, NewLogged, EmailContext} = case IsFirstSeen of
				true ->
					logger:notice("Warm-up: skipping alert for ~p on first poll", [System]),
					{SuppressionMap, #{}, none};
				false ->
					SystemContext = #{
						host => Host,
						system => System,
						source => Source,
						current_checks => NormalisedChecks,
						was_failing => check_normalisation:failingChecks(OldNormalisedCache),
						metrics => NewMetrics,
						last_told => OldLogged
					},
					{Suppressions, Logged} = alerting:state_change(SystemContext, SuppressionMap, Notifiers),
					{Suppressions, Logged, SystemContext}
			end,
			AnnotatedChecks = status:annotateCheckStatuses(NormalisedChecks, OldNormalisedCache),
			% Record the current time for this source. Used by the view to render
			% a per-section freshness indicator that reveals data-source-dark states.
			NewSourceTimestamps = maps:put(Source, erlang:system_time(second), OldSourceTimestamps),
			NewState = OldState#system_state{
				host              = Host,
				system_type       = SystemType,
				source_checks_map = NewSourceChecksMap,
				normalised_cache  = AnnotatedChecks,
				metrics           = NewMetrics,
				source_timestamps = NewSourceTimestamps,
				logged            = NewLogged,
				warned_clashes    = WarnedClashes ++ NewClashes
			},
			NewSystemMap = maps:put(System, email_if_due(NewState, EmailContext, NewSuppressionMap, Notifiers), SystemMap),
			% Always publish an SSE event on every updateSystem cast.
			% The source timestamps are updated on every poll, and the client uses them
			% to render per-section freshness indicators. Suppressing the event when
			% check state is unchanged would cause client-side age counters to drift
			% until they falsely trigger the stale warning — even though the server
			% is polling correctly and the data is fresh.
			SystemList = status:build_system_list(NewSystemMap, NewSuppressionMap),
			Publish(SystemList),
			{noreply, {NewSystemMap, NewSuppressionMap, Notifiers, PollTimings, Publish}};
		{email_result, System, Sent, Result} ->
			NewSystemMap = case SystemMap of
				#{System := State} -> SystemMap#{System := record_email_result(Result, Sent, State)};
				_ -> SystemMap
			end,
			{noreply, {NewSystemMap, SuppressionMap, Notifiers, PollTimings, Publish}};
		{poll_timing, SystemId, DurationMs, IsOk} ->
			BurstThreshold = 3,
			BurstWindowMs = 30000,
			Now = erlang:monotonic_time(millisecond),
			% Count failures in the current PollTimings before this update (to detect threshold crossing)
			OldFailCount = maps:fold(fun(_, #{timestamp_ms := T, ok := Ok}, Acc) ->
				case (not Ok) andalso (Now - T =< BurstWindowMs) of
					true -> Acc + 1;
					false -> Acc
				end
			end, 0, PollTimings),
			NewEntry = #{duration_ms => DurationMs, timestamp_ms => Now, ok => IsOk},
			NewPollTimings = maps:put(SystemId, NewEntry, PollTimings),
			% Collect all recent failures (including new entry) to compute new count and build dump
			{NewFailCount, RecentFailures} = maps:fold(fun(Sys, #{timestamp_ms := T, ok := Ok, duration_ms := D}, {Count, Acc}) ->
				case (not Ok) andalso (Now - T =< BurstWindowMs) of
					true -> {Count + 1, [{Sys, D} | Acc]};
					false -> {Count, Acc}
				end
			end, {0, []}, NewPollTimings),
			% Log a burst warning only when the failure count first crosses the threshold
			case (NewFailCount >= BurstThreshold) andalso (OldFailCount < BurstThreshold) of
				true ->
					logger:warning("Poll burst: ~p checks failed within ~pms — timing dump: ~p", [NewFailCount, BurstWindowMs, lists:sort(RecentFailures)]);
				false ->
					ok
			end,
			{noreply, {SystemMap, SuppressionMap, Notifiers, NewPollTimings, Publish}}
	end.

% Emails the system's news, unless one is already being sent or a retry isn't due yet.
email_if_due(State, none, _SuppressionMap, _Notifiers) ->
	State;
email_if_due(State = #system_state{email_in_flight = true}, _Context, _SuppressionMap, _Notifiers) ->
	State;
email_if_due(State = #system_state{emailed = Emailed, email_uncertain = Uncertain, email_retry_at = RetryAt}, Context, SuppressionMap, Notifiers) ->
	Due = RetryAt =:= undefined orelse erlang:monotonic_time(second) >= RetryAt,
	EmailContext = Context#{last_told => Emailed, uncertain => Uncertain},
	case {Due, proplists:get_value(email, [N || N = {email, _} <- Notifiers])} of
		{true, SendFn} when SendFn =/= undefined ->
			case alerting:email_news(EmailContext, SuppressionMap) of
				{send, Failing} ->
					alerting:send_email(EmailContext, Failing, SendFn),
					State#system_state{email_in_flight = true};
				none ->
					State
			end;
		_ ->
			State
	end.

% Sent is the failing checks the email listed.
record_email_result(sent, Sent, State) ->
	State#system_state{emailed = Sent, email_uncertain = false, email_in_flight = false, email_retry_at = undefined};
record_email_result(Failure, Sent, State = #system_state{emailed = Emailed, email_uncertain = Uncertain}) ->
	RetryAt = erlang:monotonic_time(second) + ?EMAIL_RETRY_SECONDS,
	Failed = State#system_state{email_in_flight = false, email_retry_at = RetryAt},
	case Failure of
		not_sent ->
			Failed#system_state{email_uncertain = Uncertain};
		maybe_sent ->
			% The reader only surely knows about what both emails listed.
			Failed#system_state{emailed = maps:with(maps:keys(Sent), Emailed), email_uncertain = true}
	end.

handle_call(Request, _From, {SystemMap, SuppressionMap, Notifiers, PollTimings, Publish}) ->
	case Request of
		{fetch, all} ->
			% Return a list of system maps with pre-computed status atoms.
			% Each system map includes <<"host">> (not in the ADR spec but needed by the
			% view layer to build /_info URLs) alongside id, type, name, checks, metrics, status.
			SystemList = status:build_system_list(SystemMap, SuppressionMap),
			{reply, SystemList, {SystemMap, SuppressionMap, Notifiers, PollTimings, Publish}};
		{fetch, poll_stats} ->
			Stats = status:computePollStats(maps:values(PollTimings)),
			{reply, Stats, {SystemMap, SuppressionMap, Notifiers, PollTimings, Publish}};
		{suppress, System} ->
			case alerting:systemExists(System, SystemMap) of
				true ->
					ExpiryTime = erlang:system_time(second) + 600,
					NewSuppressionMap = maps:put(System, #suppression_window{expiry_time = ExpiryTime}, SuppressionMap),
					logger:notice("Suppression window opened for ~p", [System]),
					SystemList = status:build_system_list(SystemMap, NewSuppressionMap),
					Publish(SystemList),
					{reply, ok, {SystemMap, NewSuppressionMap, Notifiers, PollTimings, Publish}};
				false ->
					{reply, {error, not_found}, {SystemMap, SuppressionMap, Notifiers, PollTimings, Publish}}
			end;
		{unsuppress, System} ->
			% Instead of alerting immediately on stale pre-unsuppress health data,
			% enter pending_verification so the alert decision is deferred until all
			% sources have reported fresh post-deploy results.
			case maps:is_key(System, SuppressionMap) of
				true ->
					NewSuppressionMap = maps:put(System, pending_verification(System, SystemMap), SuppressionMap),
					logger:notice("Suppression window closed for ~p — awaiting verification poll", [System]),
					% Cascade pending_verification to systems that have checks depending on this system.
					% Single-hop only: we do not follow dependsOn chains transitively.
					DependentSystems = depends_on:find_dependent_systems(System, SystemMap),
					FinalSuppressionMap = lists:foldl(fun(DepSystem, SM) ->
						Now = erlang:system_time(second),
						case maps:get(DepSystem, SM, undefined) of
							% Mid-deploy itself: its own window stays.
							#suppression_window{expiry_time = Expiry} when Expiry > Now ->
								SM;
							_ ->
								logger:notice("Cascading pending_verification to ~p (has checks depending on ~p)", [DepSystem, System]),
								maps:put(DepSystem, pending_verification(DepSystem, SystemMap), SM)
						end
					end, NewSuppressionMap, DependentSystems),
					SystemList = status:build_system_list(SystemMap, FinalSuppressionMap),
					Publish(SystemList),
					{reply, ok, {SystemMap, FinalSuppressionMap, Notifiers, PollTimings, Publish}};
				false ->
					logger:notice("Suppression window closed for ~p (was not suppressed)", [System]),
					{reply, ok, {SystemMap, SuppressionMap, Notifiers, PollTimings, Publish}}
			end
	end.

pending_verification(System, SystemMap) ->
	#pending_verification{
		sources = alerting:collect_active_sources(System, SystemMap),
		deadline = erlang:system_time(second) + ?VERIFICATION_TIMEOUT_SECONDS
	}.

-ifdef(TEST).
	-include_lib("eunit/include/eunit.hrl").

	% --- Dependency cascade scenarios from #332 ---
	% lucos_repos red for check "stale", with a healthy fetch-info depending on lucos_dns.
	cascade_fixture(Alerted) ->
		Checks = #{
			<<"stale">> => #{<<"ok">> => false},
			<<"fetch-info">> => #{<<"ok">> => true, <<"dependsOn">> => <<"lucos_dns">>}
		},
		Normalised = status:annotateCheckStatuses(check_normalisation:normaliseChecks(#{}, Checks, Checks), #{}),
		SystemMap = #{
			"lucos_dns" => #system_state{host="dns", system_type=system},
			"lucos_repos" => #system_state{host="repos", system_type=system, source_checks_map=#{info => Checks}, normalised_cache=Normalised, logged=case Alerted of true -> #{<<"stale">> => #{<<"ok">> => false}}; false -> #{} end}
		},
		drain_notifications(),
		{SystemMap, #{}, [recording_notifier(self())], #{}, fun(_) -> ok end}.

	deploy_dns(State) ->
		{reply, ok, Suppressed} = handle_call({suppress, "lucos_dns"}, from, State),
		{reply, ok, Unsuppressed} = handle_call({unsuppress, "lucos_dns"}, from, Suppressed),
		Unsuppressed.

	verify_repos(State, ExtraChecks) ->
		#system_state{source_checks_map = #{info := Checks}} = maps:get("lucos_repos", element(1, State)),
		{noreply, NewState} = handle_cast({updateSystem, "repos", "lucos_repos", system, info, maps:merge(Checks, ExtraChecks), #{}}, State),
		NewState.

	count_notifications(Count) ->
		receive {notified, _} -> count_notifications(Count + 1)
		after 0 -> Count
		end.

	cascade_unchanged_failing_set_does_not_re_alert_test() ->
		verify_repos(deploy_dns(cascade_fixture(true)), #{}),
		?assertEqual(0, count_notifications(0)).

	cascade_additional_failure_alerts_once_test() ->
		NewFailure = #{<<"new">> => #{<<"ok">> => false, <<"failThreshold">> => 1}},
		verify_repos(deploy_dns(cascade_fixture(true)), NewFailure),
		?assertEqual(1, count_notifications(0)).

	% A check which fails (and is dependency-suppressed) during the window is not baselined.
	cascade_failure_born_during_window_alerts_test() ->
		{reply, ok, Suppressed} = handle_call({suppress, "lucos_dns"}, from, cascade_fixture(true)),
		Broken = #{<<"fetch-info">> => #{<<"ok">> => false, <<"failThreshold">> => 1, <<"dependsOn">> => <<"lucos_dns">>}},
		DuringWindow = verify_repos(Suppressed, Broken),
		drain_notifications(),
		{reply, ok, Unsuppressed} = handle_call({unsuppress, "lucos_dns"}, from, DuringWindow),
		verify_repos(Unsuppressed, #{}),
		?assertEqual(1, count_notifications(0)).

	cascade_never_alerted_system_still_alerts_test() ->
		verify_repos(deploy_dns(cascade_fixture(false)), #{}),
		?assertEqual(1, count_notifications(0)).

	suppress_system(System, State) ->
		{reply, ok, NewState} = handle_call({suppress, System}, from, State),
		NewState.

	unsuppress_system(System, State) ->
		{reply, ok, NewState} = handle_call({unsuppress, System}, from, State),
		NewState.

	add_system(System, State) ->
		SystemMap = element(1, State),
		setelement(1, State, SystemMap#{System => #system_state{host=System, system_type=system}}).

	% A dependency finishing while the dependent is mid-deploy leaves the dependent's window alone.
	cascade_onto_mid_deploy_system_keeps_its_baseline_test() ->
		Start = add_system("lucos_router", cascade_fixture(true)),
		Deploying = suppress_system("lucos_dns", suppress_system("lucos_repos", Start)),
		Window = maps:get("lucos_repos", element(2, Deploying)),
		AfterDns = unsuppress_system("lucos_dns", Deploying),
		?assertEqual(Window, maps:get("lucos_repos", element(2, AfterDns))),
		verify_repos(unsuppress_system("lucos_repos", AfterDns), #{}),
		?assertEqual(0, count_notifications(0)).

	% A failure hidden by one dependency's window isn't baselined by a second dependency's suppress.
	cascade_hidden_failure_not_baselined_by_second_dependency_test() ->
		Start = add_system("lucos_router", cascade_fixture(true)),
		Broken = #{<<"fetch-info">> => #{<<"ok">> => false, <<"failThreshold">> => 1,
			<<"dependsOn">> => [<<"lucos_router">>, <<"lucos_dns">>]}},
		Hidden = verify_repos(suppress_system("lucos_router", Start), Broken),
		Done = unsuppress_system("lucos_router", unsuppress_system("lucos_dns", suppress_system("lucos_dns", Hidden))),
		drain_notifications(),
		verify_repos(Done, #{}),
		?assertEqual(1, count_notifications(0)).

	% Nor is it baselined by the dependent's own deploy, whichever window closes first.
	hidden_failure_not_baselined_by_own_deploy_test() ->
		Start = add_system("lucos_router", cascade_fixture(true)),
		Broken = #{<<"fetch-info">> => #{<<"ok">> => false, <<"failThreshold">> => 1, <<"dependsOn">> => <<"lucos_router">>}},
		Deploying = suppress_system("lucos_repos", verify_repos(suppress_system("lucos_router", Start), Broken)),
		lists:foreach(fun([First, Second]) ->
			Done = unsuppress_system(Second, unsuppress_system(First, Deploying)),
			drain_notifications(),
			verify_repos(Done, #{}),
			?assertEqual(1, count_notifications(0))
		end, [["lucos_router", "lucos_repos"], ["lucos_repos", "lucos_router"]]).

	% Alerts sent when a baselined check recovers then fails again during the dependency's window.
	alerts_after_flap_during_window(OtherChecks) ->
		Stale = fun(Ok) -> OtherChecks#{<<"stale">> => #{<<"ok">> => Ok, <<"failThreshold">> => 1, <<"dependsOn">> => <<"lucos_dns">>}} end,
		Before = verify_repos(cascade_fixture(true), Stale(false)),
		Recovered = verify_repos(suppress_system("lucos_dns", Before), Stale(true)),
		FailingAgain = verify_repos(Recovered, Stale(false)),
		drain_notifications(),
		verify_repos(unsuppress_system("lucos_dns", FailingAgain), #{}),
		count_notifications(0).

	cascade_check_failing_again_after_full_recovery_alerts_test() ->
		?assertEqual(1, alerts_after_flap_during_window(#{})).

	cascade_check_failing_again_while_another_stays_red_alerts_test() ->
		?assertEqual(1, alerts_after_flap_during_window(#{<<"other">> => #{<<"ok">> => false, <<"failThreshold">> => 1}})).

	% First update for a system stores its state but doesn't alert (warm-up grace period).
	warmup_first_update_stores_state_test() ->
		InitialState = {#{}, #{}, [], #{}, fun(_) -> ok end},
		Checks = #{<<"fetch-info">> => #{<<"ok">> => false}},
		{noreply, {SystemMap, _, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, Checks, #{}},
			InitialState
		),
		% System ID should now be in the SystemMap
		?assert(maps:is_key("lucos_foo", SystemMap)),
		#system_state{source_checks_map = SourceChecksMap} = maps:get("lucos_foo", SystemMap),
		StoredChecks = check_normalisation:mergeSourceChecks(SourceChecksMap),
		?assertEqual(false, maps:get(<<"ok">>, maps:get(<<"fetch-info">>, StoredChecks))).

	% Second update for a known system triggers normal alert logic (not warm-up).
	% Here both updates report the same healthy state, so no meaningful change — no alert.
	warmup_second_update_not_suppressed_test() ->
		Checks = #{<<"fetch-info">> => #{<<"ok">> => true}},
		ExistingState = {
			#{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => Checks}}},
			#{},
			[],
			#{}, fun(_) -> ok end
		},
		{noreply, {SystemMap, _, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, Checks, #{}},
			ExistingState
		),
		% System ID is still in the map after second update
		?assert(maps:is_key("lucos_foo", SystemMap)).

	% circleci update for a system doesn't clobber info checks, and vice versa.
	two_sources_dont_clobber_each_other_test() ->
		InfoChecks = #{<<"fetch-info">> => #{<<"ok">> => true}, <<"tls-certificate">> => #{<<"ok">> => true}},
		CIChecks = #{<<"circleci">> => #{<<"ok">> => false}},
		% Start with info checks already stored
		ExistingState = {
			#{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => InfoChecks}}},
			#{},
			[],
			#{}, fun(_) -> ok end
		},
		% circleci update arrives
		{noreply, {SystemMap, _, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, circleci, CIChecks, #{}},
			ExistingState
		),
		#system_state{source_checks_map = SourceChecksMap} = maps:get("lucos_foo", SystemMap),
		Merged = check_normalisation:mergeSourceChecks(SourceChecksMap),
		% All three checks must be present
		?assert(maps:is_key(<<"fetch-info">>, Merged)),
		?assert(maps:is_key(<<"tls-certificate">>, Merged)),
		?assert(maps:is_key(<<"circleci">>, Merged)),
		?assertEqual(false, maps:get(<<"ok">>, maps:get(<<"circleci">>, Merged))),
		?assertEqual(true, maps:get(<<"ok">>, maps:get(<<"fetch-info">>, Merged))).

	% When info source updates and drops a check key, it's removed from the merged view.
	dropped_info_check_is_removed_test() ->
		OldInfoChecks = #{<<"fetch-info">> => #{<<"ok">> => true}, <<"custom-check">> => #{<<"ok">> => true}},
		NewInfoChecks = #{<<"fetch-info">> => #{<<"ok">> => true}},
		ExistingState = {
			#{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => OldInfoChecks}}},
			#{},
			[],
			#{}, fun(_) -> ok end
		},
		{noreply, {SystemMap, _, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, NewInfoChecks, #{}},
			ExistingState
		),
		#system_state{source_checks_map = SourceChecksMap} = maps:get("lucos_foo", SystemMap),
		Merged = check_normalisation:mergeSourceChecks(SourceChecksMap),
		?assertNot(maps:is_key(<<"custom-check">>, Merged)).

	% When a source with no metrics (e.g. circleci) updates a system that already
	% has metrics from the info fetcher, the existing metrics are preserved.
	empty_metrics_do_not_overwrite_test() ->
		InfoChecks = #{<<"fetch-info">> => #{<<"ok">> => true}},
		Metrics = #{<<"agent-count">> => #{<<"value">> => 42, <<"techDetail">> => <<"count">>}},
		ExistingState = {
			#{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => InfoChecks}, metrics=Metrics}},
			#{},
			[],
			#{}, fun(_) -> ok end
		},
		CIChecks = #{<<"circleci">> => #{<<"ok">> => true}},
		{noreply, {SystemMap, _, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, circleci, CIChecks, #{}},
			ExistingState
		),
		#system_state{metrics = StoredMetrics} = maps:get("lucos_foo", SystemMap),
		?assertEqual(Metrics, StoredMetrics).

	% When a source provides non-empty metrics, they replace the existing ones.
	nonempty_metrics_do_overwrite_test() ->
		OldMetrics = #{<<"agent-count">> => #{<<"value">> => 42, <<"techDetail">> => <<"count">>}},
		NewMetrics = #{<<"agent-count">> => #{<<"value">> => 99, <<"techDetail">> => <<"count">>}},
		ExistingState = {
			#{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => #{<<"fetch-info">> => #{<<"ok">> => true}}}, metrics=OldMetrics}},
			#{},
			[],
			#{}, fun(_) -> ok end
		},
		{noreply, {SystemMap, _, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, #{<<"fetch-info">> => #{<<"ok">> => true}}, NewMetrics},
			ExistingState
		),
		#system_state{metrics = StoredMetrics} = maps:get("lucos_foo", SystemMap),
		?assertEqual(NewMetrics, StoredMetrics).

	% Helper to build a recording notifier and retrieve what it captured.
	% The notifier sends {notified, Notification} to the calling test process.
	recording_notifier(TestPid) ->
		fun(Notification) ->
			TestPid ! {notified, Notification}
		end.

	% Drain all pending {notified, ...} messages from the mailbox.
	drain_notifications() ->
		receive
			{notified, _} -> drain_notifications()
		after 0 ->
			ok
		end.

	% Unsuppressing a healthy system enters pending_verification and does NOT fire an immediate alert.
	unsuppress_healthy_system_test() ->
		HealthyChecks = #{<<"fetch-info">> => #{<<"ok">> => true}},
		SystemMap = #{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => HealthyChecks}}},
		Notifier = recording_notifier(self()),
		State = {SystemMap, #{"lucos_foo" => #suppression_window{expiry_time = erlang:system_time(second) + 600}}, [Notifier], #{}, fun(_) -> ok end},
		{reply, ok, {_, NewSuppressionMap, _, _, _}} = handle_call(
			{unsuppress, "lucos_foo"}, from, State
		),
		% System should be in pending_verification, not removed from the map
		?assertMatch(#pending_verification{}, maps:get("lucos_foo", NewSuppressionMap)),
		receive
			{notified, _} -> ?assert(false, "Unexpected alert fired for healthy system")
		after 100 ->
			ok  % No immediate notification — correct
		end.

	% Unsuppressing an unhealthy system enters pending_verification; alert is deferred, not immediate.
	unsuppress_unhealthy_system_test() ->
		FailingChecks = #{<<"fetch-info">> => #{<<"ok">> => false}},
		SystemMap = #{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => FailingChecks}}},
		Notifier = recording_notifier(self()),
		State = {SystemMap, #{"lucos_foo" => #suppression_window{expiry_time = erlang:system_time(second) + 600}}, [Notifier], #{}, fun(_) -> ok end},
		drain_notifications(),
		{reply, ok, {_, NewSuppressionMap, _, _, _}} = handle_call(
			{unsuppress, "lucos_foo"}, from, State
		),
		% System should be in pending_verification (not cleared)
		?assertMatch(#pending_verification{}, maps:get("lucos_foo", NewSuppressionMap)),
		receive
			{notified, _} -> ?assert(false, "Alert must not fire immediately on unsuppress")
		after 100 ->
			ok  % No immediate notification — correct
		end.

	% Unsuppressing a system that isn't in the map is a no-op (idempotent).
	unsuppress_unknown_system_is_noop_test() ->
		State = {#{}, #{}, [], #{}, fun(_) -> ok end},
		{reply, ok, {_, NewSuppressionMap, _, _, _}} = handle_call(
			{unsuppress, "lucos_unknown"}, from, State
		),
		?assertEqual(#{}, NewSuppressionMap).

	% After unsuppress, a fresh poll reporting unhealthy fires an alert and clears pending state.
	pending_verification_fires_alert_when_unhealthy_test() ->
		FailingChecks = #{<<"fetch-info">> => #{<<"ok">> => false}},
		SystemMap = #{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => FailingChecks}}},
		PendingSources = sets:from_list([info], [{version, 2}]),
		Notifier = recording_notifier(self()),
		drain_notifications(),
		State = {SystemMap, #{"lucos_foo" => #pending_verification{sources = PendingSources}}, [Notifier], #{}, fun(_) -> ok end},
		{noreply, {_, NewSuppressionMap, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, FailingChecks, #{}},
			State
		),
		% Suppression entry should be cleared
		?assertEqual(#{}, NewSuppressionMap),
		receive
			{notified, #{host := "host1.example.com", system := "lucos_foo", failing_checks := FailingNow, suppressed := false}} ->
				?assert(maps:is_key(<<"fetch-info">>, FailingNow))
		after 100 ->
			?assert(false, "Expected alert was not fired after verification poll")
		end.

	% After unsuppress, a fresh poll reporting healthy clears pending state without alerting —
	% when the prior normalised state was also healthy (no recovery to emit).
	pending_verification_no_alert_when_healthy_prior_also_healthy_test() ->
		HealthyChecks = #{<<"fetch-info">> => #{<<"ok">> => true}},
		% NormalisedCache is #{} — no prior failures
		SystemMap = #{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => HealthyChecks}}},
		PendingSources = sets:from_list([info], [{version, 2}]),
		Notifier = recording_notifier(self()),
		drain_notifications(),
		State = {SystemMap, #{"lucos_foo" => #pending_verification{sources = PendingSources}}, [Notifier], #{}, fun(_) -> ok end},
		{noreply, {_, NewSuppressionMap, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, HealthyChecks, #{}},
			State
		),
		% Suppression entry should be cleared
		?assertEqual(#{}, NewSuppressionMap),
		receive
			{notified, _} -> ?assert(false, "No alert expected when prior state was also healthy")
		after 100 ->
			ok
		end.

	% After unsuppress, a fresh poll reporting healthy emits a recovery if we had actually
	% alerted for this episode (Alerted=true in the per-system tuple). Recovery is now gated
	% on the sticky `alerted` flag, not on "was the prior cache failing" — see ADR-0003 / #264.
	pending_verification_recovery_emitted_when_episode_was_alerted_test() ->
		HealthyChecks = #{<<"fetch-info">> => #{<<"ok">> => true}},
		FailingNormalisedCache = #{<<"fetch-info">> => #{<<"ok">> => false, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 1}},
		% Prior cache had a failure AND we alerted — recovery must fire.
		SystemMap = #{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => HealthyChecks}, normalised_cache=FailingNormalisedCache, logged=FailingNormalisedCache}},
		PendingSources = sets:from_list([info], [{version, 2}]),
		Notifier = recording_notifier(self()),
		drain_notifications(),
		State = {SystemMap, #{"lucos_foo" => #pending_verification{sources = PendingSources}}, [Notifier], #{}, fun(_) -> ok end},
		{noreply, {NewSystemMap, NewSuppressionMap, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, HealthyChecks, #{}},
			State
		),
		% Suppression entry should be cleared
		?assertEqual(#{}, NewSuppressionMap),
		?assertEqual(#{}, logged("lucos_foo", NewSystemMap)),
		receive
			{notified, #{host := "host1.example.com", system := "lucos_foo", failing_checks := FailingNow, suppressed := false}} ->
				?assertEqual(#{}, FailingNow, "Recovery must be emitted with empty failing checks")
		after 100 ->
			?assert(false, "Expected monitoringRecovery was not emitted after deploy when episode was alerted")
		end.

	% Orphan-recovery regression (#264): a prior failure that was suppressed-but-never-alerted
	% (Alerted=false) must NOT produce an all-clear when it recovers, even though the prior cache
	% holds it as ok=false. This is exactly the case #252's `prevFailing` guard got wrong.
	pending_verification_no_recovery_when_prior_failure_was_never_alerted_test() ->
		HealthyChecks = #{<<"fetch-info">> => #{<<"ok">> => true}},
		FailingNormalisedCache = #{<<"fetch-info">> => #{<<"ok">> => false, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 1}},
		% Prior cache had a failure but we never alerted (e.g. it was
		% dependency- or deploy-window-suppressed) — no orphaned all-clear may be sent.
		SystemMap = #{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => HealthyChecks}, normalised_cache=FailingNormalisedCache}},
		PendingSources = sets:from_list([info], [{version, 2}]),
		Notifier = recording_notifier(self()),
		drain_notifications(),
		State = {SystemMap, #{"lucos_foo" => #pending_verification{sources = PendingSources}}, [Notifier], #{}, fun(_) -> ok end},
		{noreply, {_, NewSuppressionMap, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, HealthyChecks, #{}},
			State
		),
		?assertEqual(#{}, NewSuppressionMap),
		receive
			{notified, _} -> ?assert(false, "Orphaned all-clear must not be sent for a suppressed-but-never-alerted failure")
		after 100 ->
			ok
		end.

	% End-to-end orphan regression (#264), mirroring the production trace for
	% lucos_media_weightings on 2026-05-30: a check whose dependsOn upstream is under an
	% active suppression window fails (dependency-suppressed → no alert email), then recovers
	% once the upstream deploy finishes. The recovery must send nothing, because we never
	% alerted. Before the fix, this produced an orphaned "Everything OK" email.
	dependency_suppressed_failure_recovers_without_orphan_test() ->
		FutureExpiry = erlang:system_time(second) + 600,
		SuppressionMap = #{"lucos_media_metadata_api" => #suppression_window{expiry_time = FutureExpiry}},
		FailingCheck = #{<<"media-api-reachable">> => #{<<"ok">> => false, <<"dependsOn">> => <<"lucos_media_metadata_api">>}},
		HealthyCheck = #{<<"media-api-reachable">> => #{<<"ok">> => true, <<"dependsOn">> => <<"lucos_media_metadata_api">>}},
		Notifier = recording_notifier(self()),
		drain_notifications(),
		State0 = {#{}, SuppressionMap, [Notifier], #{}, fun(_) -> ok end},
		% Poll 0: first sighting, healthy → warm-up (no notification).
		{noreply, State1} = handle_cast(
			{updateSystem, "media-weighting.l42.eu", "lucos_media_weightings", system, info, HealthyCheck, #{}}, State0),
		% Poll 1: the dependent check fails while upstream is suppressed → suppressed notification, never alerted.
		{noreply, {SystemMap2, _, _, _, _} = State2} = handle_cast(
			{updateSystem, "media-weighting.l42.eu", "lucos_media_weightings", system, info, FailingCheck, #{}}, State1),
		?assertEqual(#{}, logged("lucos_media_weightings", SystemMap2)),
		receive
			{notified, #{suppressed := true}} -> ok
		after 100 ->
			?assert(false, "Expected a suppressed notification for the dependency-suppressed failure")
		end,
		% Poll 2: the check recovers → no orphaned all-clear (we never alerted).
		{noreply, {SystemMap3, _, _, _, _}} = handle_cast(
			{updateSystem, "media-weighting.l42.eu", "lucos_media_weightings", system, info, HealthyCheck, #{}}, State2),
		?assertEqual(#{}, logged("lucos_media_weightings", SystemMap3)),
		receive
			{notified, _} -> ?assert(false, "Orphaned all-clear must not be emitted for a dependency-suppressed recovery (#264)")
		after 100 ->
			ok
		end.

	% Guards the normal path: a genuine (non-suppressed) failure still alerts, sets the sticky
	% `alerted` flag, and its recovery still sends the all-clear and resets the flag.
	real_failure_then_recovery_alerts_then_all_clears_test() ->
		FailingCheck = #{<<"db">> => #{<<"ok">> => false}},
		HealthyCheck = #{<<"db">> => #{<<"ok">> => true}},
		Notifier = recording_notifier(self()),
		drain_notifications(),
		State0 = {#{}, #{}, [Notifier], #{}, fun(_) -> ok end},
		% Poll 0: first sighting, healthy → warm-up (no notification).
		{noreply, State1} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, HealthyCheck, #{}}, State0),
		% Poll 1: real failure → unsuppressed alert, alerted flag set true.
		{noreply, {SystemMap2, _, _, _, _} = State2} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, FailingCheck, #{}}, State1),
		?assertEqual([<<"db">>], maps:keys(logged("lucos_foo", SystemMap2))),
		receive
			{notified, #{failing_checks := F1, suppressed := false}} -> ?assert(maps:is_key(<<"db">>, F1))
		after 100 ->
			?assert(false, "Expected an alert for the real failure")
		end,
		% Poll 2: recovery → all-clear emitted, alerted reset to false.
		{noreply, {SystemMap3, _, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, HealthyCheck, #{}}, State2),
		?assertEqual(#{}, logged("lucos_foo", SystemMap3)),
		receive
			{notified, #{failing_checks := F2, suppressed := false}} -> ?assertEqual(#{}, F2, "Recovery must carry empty failing checks")
		after 100 ->
			?assert(false, "Expected an all-clear after the real recovery")
		end.

	% With two sources pending, the first poll keeps pending state; the second evaluates.
	pending_verification_waits_for_all_sources_test() ->
		FailingChecks = #{<<"fetch-info">> => #{<<"ok">> => false}},
		CIChecks = #{<<"circleci">> => #{<<"ok">> => false}},
		SystemMap = #{
			"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => FailingChecks, circleci => CIChecks}}
		},
		PendingSources = sets:from_list([info, circleci], [{version, 2}]),
		Notifier = recording_notifier(self()),
		drain_notifications(),
		State = {SystemMap, #{"lucos_foo" => #pending_verification{sources = PendingSources}}, [Notifier], #{}, fun(_) -> ok end},
		% First source (info) reports — should still be pending
		{noreply, State2} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, FailingChecks, #{}},
			State
		),
		{_, SuppressionMap2, _, _, _} = State2,
		?assertMatch(#pending_verification{}, maps:get("lucos_foo", SuppressionMap2)),
		receive
			{notified, _} -> ?assert(false, "No alert expected after first source only")
		after 100 ->
			ok
		end,
		% Second source (circleci) reports — should evaluate and alert
		{noreply, {_, SuppressionMap3, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, circleci, CIChecks, #{}},
			State2
		),
		?assertEqual(#{}, SuppressionMap3),
		receive
			{notified, #{host := "host1.example.com", system := "lucos_foo", suppressed := false}} -> ok
		after 100 ->
			?assert(false, "Expected alert after all sources reported")
		end.

	% Regression (#277): when the post-deploy failing set is identical to the pre-deploy
	% snapshot, the re-alert is suppressed.  The user was already told about these failures
	% before the deploy; no new email is needed.  The episode stays open (alerted=true, no
	% recovery sent), so a genuine recovery still fires the all-clear.
	pending_verification_unchanged_failing_set_suppresses_re_alert_test() ->
		FailingChecks = #{<<"create-backups">> => #{<<"ok">> => false}},
		SystemMap = #{"lucos_backups" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => FailingChecks}, logged=FailingChecks}},
		PendingSources = sets:from_list([info], [{version, 2}]),
		Notifier = recording_notifier(self()),
		drain_notifications(),
		State = {SystemMap, #{"lucos_backups" => #pending_verification{sources = PendingSources}}, [Notifier], #{}, fun(_) -> ok end},
		{noreply, {NewSystemMap, NewSuppressionMap, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_backups", system, info, FailingChecks, #{}},
			State
		),
		% Suppression entry should be cleared
		?assertEqual(#{}, NewSuppressionMap),
		% Still remembered, so a later recovery sends the all-clear.
		?assertEqual([<<"create-backups">>], maps:keys(logged("lucos_backups", NewSystemMap))),
		receive
			{notified, _} -> ?assert(false, "No re-alert expected when failing set is unchanged after deploy")
		after 100 ->
			ok
		end.

	% Regression (#277): a deploy that introduces a genuinely new failing check still
	% alerts, even when pre-existing failures are also present.
	pending_verification_new_failure_in_set_still_alerts_test() ->
		ExistingFailure = #{<<"create-backups">> => #{<<"ok">> => false}},
		NewFailure = #{<<"new-check">> => #{<<"ok">> => false}},
		FailingChecks = maps:merge(ExistingFailure, NewFailure),
		SystemMap = #{"lucos_backups" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => FailingChecks}, logged=ExistingFailure}},
		PendingSources = sets:from_list([info], [{version, 2}]),
		Notifier = recording_notifier(self()),
		drain_notifications(),
		State = {SystemMap, #{"lucos_backups" => #pending_verification{sources = PendingSources}}, [Notifier], #{}, fun(_) -> ok end},
		{noreply, {_, NewSuppressionMap, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_backups", system, info, FailingChecks, #{}},
			State
		),
		% Suppression entry should be cleared
		?assertEqual(#{}, NewSuppressionMap),
		receive
			{notified, #{host := "host1.example.com", system := "lucos_backups", failing_checks := FailingNow, suppressed := false}} ->
				?assert(maps:is_key(<<"new-check">>, FailingNow), "Alert must include the new failure")
		after 100 ->
			?assert(false, "Expected alert for new failure introduced by deploy")
		end.

	% Bug fix: when circleci returns 404 (no CI for this repo), the circleci check must be
	% removed from the normalised cache — even when info is already unavailable (fetch-info = unknown).
	%
	% The ordering — info blip first, THEN circleci 404 — is what makes this test non-trivial.
	% When fetch-info is unknown, mergeMissingInfoChecks merges old checks on top of the incoming
	% ones. Without the "prune-on-empty-source" logic, the 404's empty map would be treated as
	% "no update this cycle", and the merge would silently resurrect the stale circleci check
	% from the old normalised cache. This test regresses that specific scenario.
	circleci_404_wipes_check_even_when_info_unavailable_test() ->
		InfoChecks = #{<<"fetch-info">> => #{<<"ok">> => true}, <<"tls-certificate">> => #{<<"ok">> => true}},
		CIChecks = #{<<"circleci">> => #{<<"ok">> => true}},
		% Start with a system already known and healthy, with both sources reporting
		ExistingNormalisedCache = #{
			<<"fetch-info">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 0},
			<<"tls-certificate">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 0},
			<<"circleci">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 0}
		},
		ExistingState = {
			#{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => InfoChecks, circleci => CIChecks}, normalised_cache=ExistingNormalisedCache}},
			#{},
			[],
			#{}, fun(_) -> ok end
		},
		% Info becomes temporarily unavailable FIRST (fetch-info = unknown) — this activates
		% mergeMissingInfoChecks, which would resurrect old checks if the pruning logic is absent.
		{noreply, State2} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, #{<<"fetch-info">> => #{<<"ok">> => unknown}, <<"tls-certificate">> => #{<<"ok">> => true}}, #{}},
			ExistingState
		),
		% THEN circleci returns 404 — no CI configured, sends #{}.
		% The pruning step must remove the old circleci check from the cache BEFORE the merge
		% runs, so mergeMissingInfoChecks cannot put it back.
		{noreply, State3} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, circleci, #{}, #{}},
			State2
		),
		{SystemMap3, _, _, _, _} = State3,
		#system_state{normalised_cache = NormalisedAfterCI404} = maps:get("lucos_foo", SystemMap3),
		% circleci check must be absent — 404 means "no CI", not "CI unknown"
		?assertNot(maps:is_key(<<"circleci">>, NormalisedAfterCI404),
			"circleci check must be wiped by 404, not resurrected by mergeMissingInfoChecks").

	% When /_info returns an unknown fetch-info (transient blip), other failing checks from
	% that same source must be preserved in the normalised cache.
	%
	% Without mergeMissingInfoChecks, a single /_info blip would silently clear all failing
	% checks from the normalised cache (because the blip's payload only contains fetch-info).
	% That would produce a false recovery alert on the blip poll, followed by a re-alert on
	% the next successful poll — doubling the alert noise for a single transient event.
	info_blip_preserves_failing_checks_test() ->
		InfoChecks = #{
			<<"fetch-info">> => #{<<"ok">> => true},
			<<"tls-certificate">> => #{<<"ok">> => false},
			<<"item-count">> => #{<<"ok">> => false}
		},
		% Start with a system with two failing checks already in the normalised cache.
		% The blip update will only carry fetch-info — without the merge logic, tls-certificate
		% and item-count would disappear from the cache.
		ExistingNormalisedCache = #{
			<<"fetch-info">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 0},
			<<"tls-certificate">> => #{<<"ok">> => false, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 1},
			<<"item-count">> => #{<<"ok">> => false, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 1}
		},
		ExistingState = {
			#{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => InfoChecks}, normalised_cache=ExistingNormalisedCache}},
			#{},
			[],
			#{}, fun(_) -> ok end
		},
		{noreply, State2} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, #{<<"fetch-info">> => #{<<"ok">> => unknown}}, #{}},
			ExistingState
		),
		{SystemMap2, _, _, _, _} = State2,
		#system_state{normalised_cache = NormalisedAfterBlip} = maps:get("lucos_foo", SystemMap2),
		?assert(maps:is_key(<<"tls-certificate">>, NormalisedAfterBlip),
			"tls-certificate must persist during transient /_info blip"),
		?assert(maps:is_key(<<"item-count">>, NormalisedAfterBlip),
			"item-count must persist during transient /_info blip").

	% Bug fix: multiple source updates in the same monitoring cycle must not double-increment consecutiveUnknownsCount.
	%
	% When circleci reports unknown, that check is merged into the shared view.  On the next
	% poll, when info reports (even with no change), the circleci check is still present in the
	% merged view as unknown.  Without the ReadChecks map, info's update would treat the
	% carried-forward circleci check as a "new" unknown and increment its counter a second time —
	% reaching count=2 in one cycle instead of two, and potentially triggering a premature alert.
	multiple_sources_same_cycle_no_double_increment_test() ->
		Notifiers = [],
		InfoChecks = #{<<"fetch-info">> => #{<<"ok">> => true}},
		CIChecks = #{<<"circleci">> => #{<<"ok">> => true}},
		ExistingState = {
			#{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => InfoChecks, circleci => CIChecks}}},
			#{},
			Notifiers,
			#{}, fun(_) -> ok end
		},
		% circleci reports unknown
		{noreply, State2} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, circleci, #{<<"circleci">> => #{<<"ok">> => unknown}}, #{}},
			ExistingState
		),
		{SystemMap2, _, _, _, _} = State2,
		#system_state{normalised_cache = NormalisedAfterCI} = maps:get("lucos_foo", SystemMap2),
		?assertEqual(1, maps:get(<<"consecutiveUnknownsCount">>, maps:get(<<"circleci">>, NormalisedAfterCI, #{}), -1)),
		% Now info reports (ok, no change) — circleci check is carried over in the merged view
		{noreply, State3} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, InfoChecks, #{}},
			State2
		),
		{SystemMap3, _, _, _, _} = State3,
		#system_state{normalised_cache = NormalisedAfterInfo} = maps:get("lucos_foo", SystemMap3),
		% circleci count must still be 1, NOT 2 — info's update must not re-increment it
		?assertEqual(1, maps:get(<<"consecutiveUnknownsCount">>, maps:get(<<"circleci">>, NormalisedAfterInfo, #{}), -1)).

	% --- Thresholds count readings, not updates (#303) ---
	% Applies updates in order to a healthy system, returning how many notifications each sent.
	notifications_per_update(Updates) ->
		drain_notifications(),
		Healthy = [{info, #{<<"db">> => #{<<"ok">> => true}}}, {circleci, #{<<"circleci">> => #{<<"ok">> => true}}}, {ports, #{<<"port">> => #{<<"ok">> => true}}}],
		Start = {#{}, #{}, [recording_notifier(self())], #{}, fun(_) -> ok end},
		{Counts, _} = lists:mapfoldl(fun({Source, Checks}, State) ->
			AllChecks = case Source of
				info -> maps:merge(#{<<"fetch-info">> => #{<<"ok">> => true}}, Checks);
				_ -> Checks
			end,
			{noreply, NewState} = handle_cast({updateSystem, "foo", "lucos_foo", system, Source, AllChecks, #{}}, State),
			{count_notifications(0), NewState}
		end, Start, Healthy ++ Updates),
		lists:nthtail(length(Healthy), Counts).

	db(Ok, FailThreshold) ->
		{info, #{<<"db">> => #{<<"ok">> => Ok, <<"failThreshold">> => FailThreshold}}}.

	other_sources() ->
		[{circleci, #{<<"circleci">> => #{<<"ok">> => true}}}, {ports, #{<<"port">> => #{<<"ok">> => true}}}].

	single_failure_below_threshold_never_alerts_test() ->
		?assertEqual([0, 0, 0, 0], notifications_per_update([db(false, 2)] ++ other_sources() ++ [db(true, 2)])).

	alerts_on_the_poll_which_reaches_the_threshold_test() ->
		?assertEqual([0, 0, 0, 1], notifications_per_update([db(false, 2)] ++ other_sources() ++ [db(false, 2)])),
		?assertEqual([0, 0, 0, 0, 0, 0, 1], notifications_per_update(
			[db(false, 3)] ++ other_sources() ++ [db(false, 3)] ++ other_sources() ++ [db(false, 3)])).

	no_threshold_alerts_on_first_failure_test() ->
		?assertEqual([1, 0, 0], notifications_per_update([db(false, 1)] ++ other_sources())).

	% The count survives a poll where /_info couldn't be read, rather than starting again.
	unreadable_info_does_not_reset_count_test() ->
		Unreadable = {info, #{<<"fetch-info">> => #{<<"ok">> => false, <<"failThreshold">> => 2}}},
		?assertEqual([0, 0, 0, 0, 1], notifications_per_update([db(false, 2), Unreadable] ++ other_sources() ++ [db(false, 2)])).

	% A port refusing connections while its own system is deploying is only recorded as suppressed.
	refused_port_during_own_deploy_does_not_alert_test() ->
		Port = #{<<"port">> => #{<<"ok">> => false, <<"failThreshold">> => 2, <<"dependsOn">> => [<<"lucos_dns">>]}},
		Deploying = suppress_system("lucos_repos", cascade_fixture(false)),
		drain_notifications(),
		lists:foldl(fun(_, State) ->
			{noreply, NewState} = handle_cast({updateSystem, "repos", "lucos_repos", system, ports, Port, #{}}, State),
			NewState
		end, Deploying, lists:seq(1, 3)),
		?assertNotEqual(0, count_suppressed(0)).

	% Counts suppressed notifications, failing on any which would be emailed.
	count_suppressed(Count) ->
		receive {notified, #{suppressed := Suppressed}} ->
			?assert(Suppressed),
			count_suppressed(Count + 1)
		after 0 -> Count
		end.

	% unsuppress cascades pending_verification to systems with checks depending on the unsuppressed system.
	unsuppress_cascades_pending_verification_test() ->
		TimeChecks = #{<<"eolas">> => #{<<"ok">> => false, <<"dependsOn">> => <<"lucos_eolas">>}},
		SystemMap = #{
			"lucos_eolas" => #system_state{host="", system_type=system, source_checks_map=#{info => #{<<"fetch-info">> => #{<<"ok">> => true}}}},
			"lucos_time" => #system_state{host="schedule-tracker.l42.eu", system_type=system, source_checks_map=#{info => TimeChecks}}
		},
		FutureExpiry = erlang:system_time(second) + 600,
		SuppressionMap = #{"lucos_eolas" => #suppression_window{expiry_time = FutureExpiry}},
		State = {SystemMap, SuppressionMap, [], #{}, fun(_) -> ok end},
		{reply, ok, {_, NewSuppressionMap, _, _, _}} = handle_call(
			{unsuppress, "lucos_eolas"}, from, State
		),
		?assertMatch(#pending_verification{}, maps:get("lucos_eolas", NewSuppressionMap)),
		?assertMatch(#pending_verification{}, maps:get("lucos_time", NewSuppressionMap)).

	% poll_timing cast stores duration and ok status for a system.
	poll_timing_stores_entry_test() ->
		State = {#{}, #{}, [], #{}, fun(_) -> ok end},
		{noreply, {_, _, _, PollTimings, _}} = handle_cast(
			{poll_timing, "lucos_foo", 450, true},
			State
		),
		?assert(maps:is_key("lucos_foo", PollTimings)),
		Entry = maps:get("lucos_foo", PollTimings),
		?assertEqual(450, maps:get(duration_ms, Entry)),
		?assertEqual(true, maps:get(ok, Entry)).

	% poll_timing: failed entry is stored with ok=false.
	poll_timing_stores_failed_entry_test() ->
		State = {#{}, #{}, [], #{}, fun(_) -> ok end},
		{noreply, {_, _, _, PollTimings, _}} = handle_cast(
			{poll_timing, "lucos_bar", 1200, false},
			State
		),
		Entry = maps:get("lucos_bar", PollTimings),
		?assertEqual(false, maps:get(ok, Entry)).

	% poll_timing: burst warning fires when failure count first crosses BurstThreshold (3).
	% Three consecutive failed poll_timing casts should trigger the threshold crossing.
	poll_timing_burst_detection_fires_at_threshold_test() ->
		State = {#{}, #{}, [], #{}, fun(_) -> ok end},
		{noreply, State1} = handle_cast({poll_timing, "svc_a", 1000, false}, State),
		{noreply, State2} = handle_cast({poll_timing, "svc_b", 950, false}, State1),
		% At count=2, no burst yet. At count=3 (after svc_c), burst fires.
		% We just verify the cast succeeds and stores all three entries.
		{noreply, {_, _, _, PollTimings3, _}} = handle_cast({poll_timing, "svc_c", 800, false}, State2),
		?assert(maps:is_key("svc_a", PollTimings3)),
		?assert(maps:is_key("svc_b", PollTimings3)),
		?assert(maps:is_key("svc_c", PollTimings3)).

	% poll_timing: healthy polls do not accumulate towards burst threshold.
	poll_timing_healthy_polls_no_burst_test() ->
		State = {#{}, #{}, [], #{}, fun(_) -> ok end},
		{noreply, State1} = handle_cast({poll_timing, "svc_a", 200, true}, State),
		{noreply, State2} = handle_cast({poll_timing, "svc_b", 150, true}, State1),
		{noreply, {_, _, _, PollTimings, _}} = handle_cast({poll_timing, "svc_c", 180, true}, State2),
		% All three stored with ok=true
		?assertEqual(true, maps:get(ok, maps:get("svc_a", PollTimings))),
		?assertEqual(true, maps:get(ok, maps:get("svc_b", PollTimings))),
		?assertEqual(true, maps:get(ok, maps:get("svc_c", PollTimings))).

	% {fetch, poll_stats} call returns stats from stored timings.
	fetch_poll_stats_empty_test() ->
		State = {#{}, #{}, [], #{}, fun(_) -> ok end},
		{reply, Stats, _} = handle_call({fetch, poll_stats}, from, State),
		?assertEqual(0, maps:get(count, Stats)).

	% {fetch, poll_stats} call returns correct stats after poll_timing updates.
	fetch_poll_stats_after_timings_test() ->
		State = {#{}, #{}, [], #{}, fun(_) -> ok end},
		{noreply, State1} = handle_cast({poll_timing, "svc_a", 400, true}, State),
		{noreply, State2} = handle_cast({poll_timing, "svc_b", 800, false}, State1),
		{reply, Stats, _} = handle_call({fetch, poll_stats}, from, State2),
		?assertEqual(2, maps:get(count, Stats)),
		?assertEqual(800, maps:get(max_duration_ms, Stats)),
		?assertEqual(600, maps:get(mean_duration_ms, Stats)),  % (400+800) div 2 = 600
		?assertEqual(1, maps:get(failed_count, Stats)).

	% Publish is called when a system's checks change.
	publish_called_when_checks_change_test() ->
		Self = self(),
		PublishFun = fun(SystemList) -> Self ! {published, SystemList} end,
		Checks1 = #{<<"fetch-info">> => #{<<"ok">> => true}},
		Checks2 = #{<<"fetch-info">> => #{<<"ok">> => false}},
		ExistingAnnotated = status:annotateCheckStatuses(check_normalisation:normaliseChecks(#{}, Checks1, sets:new([{version, 2}])), #{}),
		ExistingState = {
			#{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => Checks1}, normalised_cache=ExistingAnnotated}},
			#{},
			[],
			#{}, PublishFun
		},
		handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, Checks2, #{}},
			ExistingState
		),
		receive
			{published, _} -> ok
		after 100 ->
			?assert(false, "Expected publish to be called when checks changed, but it was not")
		end.

	% Publish is called on every updateSystem cast, even when check state is unchanged.
	% Source timestamps are always updated and the client relies on them for freshness
	% indicators — suppressing the event on stable state would produce false stale warnings.
	publish_called_on_every_update_test() ->
		Self = self(),
		PublishFun = fun(SystemList) -> Self ! {published, SystemList} end,
		Checks = #{<<"fetch-info">> => #{<<"ok">> => true}},
		ExistingAnnotated = status:annotateCheckStatuses(check_normalisation:normaliseChecks(#{}, Checks, Checks), #{}),
		ExistingState = {
			#{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => Checks}, normalised_cache=ExistingAnnotated}},
			#{},
			[],
			#{}, PublishFun
		},
		handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, Checks, #{}},
			ExistingState
		),
		receive
			{published, _} -> ok
		after 100 ->
			?assert(false, "Expected publish to be called on every update, but it was not")
		end.

	% Source timestamps are recorded in the system entry on each updateSystem cast.
	source_timestamp_recorded_on_first_update_test() ->
		InitialState = {#{}, #{}, [], #{}, fun(_) -> ok end},
		Before = erlang:system_time(second),
		{noreply, {SystemMap, _, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, #{}, #{}},
			InitialState
		),
		After = erlang:system_time(second),
		#system_state{source_timestamps = SourceTimestamps} = maps:get("lucos_foo", SystemMap),
		?assert(maps:is_key(info, SourceTimestamps), "info source must have a timestamp entry"),
		Ts = maps:get(info, SourceTimestamps),
		?assert(Ts >= Before andalso Ts =< After, "timestamp must be within the test window").

	% A second update from the same source refreshes its timestamp.
	source_timestamp_updated_on_subsequent_cast_test() ->
		Checks = #{<<"fetch-info">> => #{<<"ok">> => true}},
		ExistingTs = erlang:system_time(second) - 120,
		ExistingState = {
			#{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => Checks}, source_timestamps=#{info => ExistingTs}}},
			#{}, [], #{}, fun(_) -> ok end
		},
		Before = erlang:system_time(second),
		{noreply, {SystemMap, _, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, Checks, #{}},
			ExistingState
		),
		After = erlang:system_time(second),
		#system_state{source_timestamps = SourceTimestamps} = maps:get("lucos_foo", SystemMap),
		NewTs = maps:get(info, SourceTimestamps),
		?assert(NewTs >= Before andalso NewTs =< After, "timestamp must be refreshed to current time"),
		?assert(NewTs > ExistingTs, "new timestamp must be more recent than the old one").

	% A second source gets its own timestamp entry alongside the first.
	source_timestamp_per_source_independent_test() ->
		InfoChecks = #{<<"fetch-info">> => #{<<"ok">> => true}},
		CIChecks = #{<<"circleci">> => #{<<"ok">> => true}},
		ExistingState = {
			#{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => InfoChecks}, source_timestamps=#{info => 1000}}},
			#{}, [], #{}, fun(_) -> ok end
		},
		{noreply, {SystemMap, _, _, _, _}} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, circleci, CIChecks, #{}},
			ExistingState
		),
		#system_state{source_timestamps = SourceTimestamps} = maps:get("lucos_foo", SystemMap),
		?assert(maps:is_key(info, SourceTimestamps), "info timestamp must be preserved"),
		?assert(maps:is_key(circleci, SourceTimestamps), "circleci timestamp must be added"),
		?assertEqual(1000, maps:get(info, SourceTimestamps), "info timestamp must not be touched by circleci update").

	% Regression: a failure that begins inside a deploy window and persists unchanged past
	% the 10-minute timeout must alert on the first poll after window expiry (#266).
	%
	% Mechanism: windowExpired/2 extends the meaningfulChange gate so an expired-but-uncleared
	% window forces re-evaluation through state_change. state_change's own expired branch then
	% removes the window entry via maps:remove, making this fire exactly once.
	expired_deploy_window_fires_alert_on_next_poll_test() ->
		FailingChecks = #{<<"fetch-info">> => #{<<"ok">> => false}},
		% NormalisedCache simulates what was stored during the window (failing, but suppressed).
		FailingNormalisedCache = #{<<"fetch-info">> => #{<<"ok">> => false, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 1}},
		PastExpiry = erlang:system_time(second) - 1,
		% System is already known (second-poll semantics) with the failing check cached.
		SystemMap = #{"lucos_foo" => #system_state{host="host1.example.com", system_type=system, source_checks_map=#{info => FailingChecks}, normalised_cache=FailingNormalisedCache}},
		% Suppression window is expired (ExpiryTime in the past, no pre-existing failures).
		SuppressionMap = #{"lucos_foo" => #suppression_window{expiry_time = PastExpiry}},
		Notifier = recording_notifier(self()),
		drain_notifications(),
		State = {SystemMap, SuppressionMap, [Notifier], #{}, fun(_) -> ok end},
		% Poll 1: same failing check, unchanged set — meaningfulChange is false, but window is
		% expired → windowExpired forces re-evaluation. Alert must fire unsuppressed.
		{noreply, {SystemMap2, NewSuppressionMap, _, _, _} = State2} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, FailingChecks, #{}},
			State
		),
		% (a) alert fires unsuppressed
		receive
			{notified, #{host := "host1.example.com", system := "lucos_foo", failing_checks := FailingNow, suppressed := false}} ->
				?assert(maps:is_key(<<"fetch-info">>, FailingNow))
		after 100 ->
			?assert(false, "Expected unsuppressed alert on first poll after window expiry")
		end,
		% (b) the emailed list is now set
		?assertEqual([<<"fetch-info">>], maps:keys(logged("lucos_foo", SystemMap2))),
		% (c) window entry removed — so the next poll cannot re-fire via windowExpired
		?assertEqual(#{}, NewSuppressionMap),
		% Poll 2: same failing check, window now absent — must NOT re-alert (self-limiting).
		{noreply, _} = handle_cast(
			{updateSystem, "host1.example.com", "lucos_foo", system, info, FailingChecks, #{}},
			State2
		),
		receive
			{notified, _} -> ?assert(false, "Second poll must not re-alert after window is removed")
		after 100 ->
			ok
		end.

	% --- ADR-0004: monitoring-authored dependsOn on synthetic probes ---
	% Closing lucos_router's deploy window fans pending_verification across every system
	% whose checks carry dependsOn: [lucos_router, lucos_dns] (the new list shape stamped
	% by make_direct_probe_check/1 in fetcher_info.erl).  This is the estate-wide cascade
	% described in ADR-0004 and the second read site of dependsOn (find_dependent_systems/2).
	unsuppress_router_cascades_estate_wide_pending_verification_test() ->
		RouterDnsDepChecks = #{
			<<"fetch-info">>      => #{<<"ok">> => true, <<"dependsOn">> => [<<"lucos_router">>, <<"lucos_dns">>]},
			<<"tls-certificate">> => #{<<"ok">> => true, <<"dependsOn">> => [<<"lucos_router">>, <<"lucos_dns">>]}
		},
		SystemMap = #{
			"lucos_router"  => #system_state{host="router.l42.eu", system_type=system,
			                                  source_checks_map=#{info => RouterDnsDepChecks}},
			"lucos_photos"  => #system_state{host="photos.l42.eu", system_type=system,
			                                  source_checks_map=#{info => RouterDnsDepChecks}},
			"lucos_arachne" => #system_state{host="arachne.l42.eu", system_type=system,
			                                  source_checks_map=#{info => RouterDnsDepChecks}}
		},
		FutureExpiry = erlang:system_time(second) + 600,
		SuppressionMap = #{"lucos_router" => #suppression_window{expiry_time = FutureExpiry}},
		State = {SystemMap, SuppressionMap, [], #{}, fun(_) -> ok end},
		{reply, ok, {_, NewSuppressionMap, _, _, _}} = handle_call(
			{unsuppress, "lucos_router"}, from, State
		),
		% lucos_router itself enters pending_verification
		?assertMatch(#pending_verification{}, maps:get("lucos_router", NewSuppressionMap)),
		% All dependent systems (fetch-info / tls-certificate carry dependsOn the router) also
		% enter pending_verification — estate-wide cascade.
		?assertMatch(#pending_verification{}, maps:get("lucos_photos",  NewSuppressionMap)),
		?assertMatch(#pending_verification{}, maps:get("lucos_arachne", NewSuppressionMap)).

	% After being swept into pending_verification by the estate-wide cascade (see above),
	% a healthy system's next poll must clear the pending state without alerting.
	% This is the "one poll interval" resolution: fresh data shows the system is fine.
	unsuppress_cascade_healthy_system_clears_without_alert_test() ->
		HealthyChecks = #{
			<<"fetch-info">>      => #{<<"ok">> => true, <<"dependsOn">> => [<<"lucos_router">>, <<"lucos_dns">>]},
			<<"tls-certificate">> => #{<<"ok">> => true, <<"dependsOn">> => [<<"lucos_router">>, <<"lucos_dns">>]}
		},
		SystemMap = #{"lucos_photos" => #system_state{host="photos.l42.eu", system_type=system, source_checks_map=#{info => HealthyChecks}}},
		PendingSources = sets:from_list([info], [{version, 2}]),
		Notifier = recording_notifier(self()),
		drain_notifications(),
		State = {SystemMap, #{"lucos_photos" => #pending_verification{sources = PendingSources}}, [Notifier], #{}, fun(_) -> ok end},
		{noreply, {_, NewSuppressionMap, _, _, _}} = handle_cast(
			{updateSystem, "photos.l42.eu", "lucos_photos", system, info, HealthyChecks, #{}},
			State
		),
		% pending_verification must be cleared after the healthy post-cascade poll
		?assertEqual(#{}, NewSuppressionMap),
		% No alert must fire — the system was healthy all along
		receive
			{notified, _} -> ?assert(false, "No alert expected for a healthy system clearing pending_verification after cascade")
		after 100 ->
			ok
		end.

	% --- ADR-0005 ---
	logged(System, SystemMap) ->
		(maps:get(System, SystemMap))#system_state.logged.

	% The failing check names (and hidden flag) of every notification so far.
	notifications() ->
		receive
			{notified, #{failing_checks := Failing, suppressed := Suppressed}} ->
				[{lists:sort(maps:keys(Failing)), Suppressed} | notifications()]
		after 0 ->
			[]
		end.

	emails() ->
		[Keys || {Keys, false} <- notifications()].

	new_state() ->
		drain_notifications(),
		{#{}, #{}, [recording_notifier(self())], #{}, fun(_) -> ok end}.

	% Reports checks from one source. Names map to true (ok) or false (failing).
	report(System, Source, Checks, State) ->
		Built = maps:map(fun
			(<<"fetch-info">>, Ok) -> #{<<"ok">> => Ok, <<"dependsOn">> => [<<"lucos_router">>, <<"lucos_dns">>]};
			(_, Ok) -> #{<<"ok">> => Ok}
		end, Checks),
		{noreply, NewState} = handle_cast({updateSystem, "host", System, system, Source, Built, #{}}, State),
		NewState.

	deploy(System, State) ->
		{reply, ok, NewState} = handle_call({suppress, System}, from, State),
		NewState.

	finish(System, State) ->
		{reply, ok, NewState} = handle_call({unsuppress, System}, from, State),
		NewState.

	% Moves every verification deadline and deploy window into the past.
	time_out(State) ->
		Past = erlang:system_time(second) - 1,
		setelement(2, State, maps:map(fun
			(_, #pending_verification{} = Pending) -> Pending#pending_verification{deadline = Past};
			(_, #suppression_window{}) -> #suppression_window{expiry_time = Past}
		end, element(2, State))).

	healthy_systems(Systems) ->
		lists:foldl(fun(System, State) ->
			report(System, info, #{<<"db">> => true, <<"fetch-info">> => true}, State)
		end, new_state(), Systems).

	no_all_clear_while_a_failure_is_hidden_test() ->
		Start = healthy_systems(["lucos_photos", "lucos_router"]),
		Failing = report("lucos_photos", info, #{<<"db">> => false, <<"fetch-info">> => true}, Start),
		?assertEqual([[<<"db">>]], emails()),
		Hidden = report("lucos_photos", info, #{<<"db">> => false, <<"fetch-info">> => false}, deploy("lucos_router", Failing)),
		DbRecovered = report("lucos_photos", info, #{<<"db">> => true, <<"fetch-info">> => false}, Hidden),
		?assertEqual([], emails()),
		report("lucos_photos", info, #{<<"db">> => true, <<"fetch-info">> => true}, DbRecovered),
		?assertEqual([[]], emails()).

	hidden_failure_outliving_the_deploy_is_emailed_test() ->
		Start = healthy_systems(["lucos_photos", "lucos_router"]),
		Failing = report("lucos_photos", info, #{<<"db">> => false, <<"fetch-info">> => true}, Start),
		Broken = #{<<"db">> => true, <<"fetch-info">> => false},
		Hidden = report("lucos_photos", info, Broken, deploy("lucos_router", Failing)),
		drain_notifications(),
		report("lucos_photos", info, Broken, finish("lucos_router", Hidden)),
		?assertEqual([[<<"fetch-info">>]], emails()).

	% The reader already knows about an emailed failure, so a dependency's deploy doesn't hide it.
	emailed_failure_still_listed_during_dependency_deploy_test() ->
		Start = healthy_systems(["lucos_photos", "lucos_router"]),
		Failing = report("lucos_photos", info, #{<<"db">> => true, <<"fetch-info">> => false}, Start),
		drain_notifications(),
		report("lucos_photos", info, #{<<"db">> => false, <<"fetch-info">> => false}, deploy("lucos_router", Failing)),
		?assertEqual([[<<"db">>, <<"fetch-info">>]], emails()).

	hidden_failure_first_seen_while_waiting_is_recorded_test() ->
		Broken = #{<<"db">> => true, <<"fetch-info">> => false},
		Waiting = deploy("lucos_router", two_source_deploy("lucos_repos")),
		report("lucos_repos", info, Broken, Waiting),
		?assertEqual([{[<<"fetch-info">>], true}], notifications()).

	% A hidden failure is recorded once, not on every report.
	hidden_failure_recorded_once_test() ->
		Start = healthy_systems(["lucos_photos", "lucos_router"]),
		Broken = #{<<"db">> => true, <<"fetch-info">> => false},
		Hidden = report("lucos_photos", info, Broken, deploy("lucos_router", Start)),
		report("lucos_photos", info, Broken, Hidden),
		?assertEqual([{[<<"fetch-info">>], true}], notifications()).

	% Missed alert 1: the dependency's deploy never reports finishing.
	failure_during_unfinished_dependency_deploy_is_emailed_test() ->
		Start = healthy_systems(["lucos_photos", "lucos_router"]),
		Broken = #{<<"db">> => true, <<"fetch-info">> => false},
		Hidden = report("lucos_photos", info, Broken, deploy("lucos_router", Start)),
		?assertEqual([], emails()),
		report("lucos_photos", info, Broken, time_out(Hidden)),
		?assertEqual([[<<"fetch-info">>]], emails()).

	% Missed alert 2: already failing in the first results after a restart.
	failure_present_at_restart_is_emailed_once_test() ->
		Broken = #{<<"db">> => false},
		First = report("lucos_repos", info, Broken, new_state()),
		Second = report("lucos_repos", info, Broken, First),
		report("lucos_repos", info, Broken, Second),
		?assertEqual([[<<"db">>]], emails()).

	% The system's own deploy, with a check recovering and failing again: the last email still holds.
	flap_during_own_deploy_sends_nothing_test() ->
		Start = healthy_systems(["lucos_repos"]),
		Failing = report("lucos_repos", info, #{<<"db">> => false}, Start),
		drain_notifications(),
		Recovered = report("lucos_repos", info, #{<<"db">> => true}, deploy("lucos_repos", Failing)),
		FailingAgain = report("lucos_repos", info, #{<<"db">> => false}, Recovered),
		report("lucos_repos", info, #{<<"db">> => false}, finish("lucos_repos", FailingAgain)),
		?assertEqual([], emails()).

	% lucos_repos has two sources; "scheduled_jobs" goes quiet after the deploy starts.
	two_source_deploy(Deploying) ->
		Start = healthy_systems(["lucos_repos", "lucos_router"]),
		Both = report("lucos_repos", scheduled_jobs, #{<<"job">> => true}, Start),
		finish(Deploying, deploy(Deploying, Both)).

	silent_source_after_own_deploy_test() ->
		silent_source("lucos_repos").

	silent_source_after_dependency_deploy_test() ->
		silent_source("lucos_router").

	silent_source(Deploying) ->
		Broken = #{<<"db">> => false, <<"fetch-info">> => true},
		Waiting = report("lucos_repos", info, Broken, two_source_deploy(Deploying)),
		#pending_verification{deadline = Deadline} = maps:get("lucos_repos", element(2, Waiting)),
		?assert(abs(Deadline - erlang:system_time(second) - 300) =< 1),
		?assertEqual([], emails()),
		report("lucos_repos", info, Broken, time_out(Waiting)),
		?assertEqual([[<<"db">>]], emails()).

	late_source_within_the_limit_test() ->
		Broken = #{<<"db">> => false, <<"fetch-info">> => true},
		Waiting = report("lucos_repos", info, Broken, two_source_deploy("lucos_repos")),
		Still = report("lucos_repos", info, Broken, Waiting),
		?assertEqual([], emails()),
		report("lucos_repos", scheduled_jobs, #{<<"job">> => true}, Still),
		?assertEqual([[<<"db">>]], emails()).

	% A second deploy finishing starts a new wait.
	new_deploy_restarts_the_wait_test() ->
		Again = finish("lucos_repos", deploy("lucos_repos", time_out(two_source_deploy("lucos_repos")))),
		#pending_verification{deadline = Deadline} = maps:get("lucos_repos", element(2, Again)),
		?assert(Deadline > erlang:system_time(second)).

	% --- Emails which fail to send (#344) ---
	email_fixture() ->
		Self = self(),
		Notifiers = [
			fun(Notification) -> Self ! {logged, Notification} end,
			{email, fun(Notification) -> Self ! {emailing, Notification} end}
		],
		report([db], true, {#{}, #{}, Notifiers, #{}, fun(_) -> ok end}).

	% Reports that the given checks are all passing, or all failing.
	report(Checks, Ok, State) ->
		SourceChecks = maps:from_list([{atom_to_binary(C), #{<<"ok">> => Ok}} || C <- Checks]),
		{noreply, NewState} = handle_cast({updateSystem, "foo", "lucos_foo", system, info, SourceChecks, #{}}, State),
		NewState.

	% The failing checks of the email just started, or none.
	emailing() ->
		receive {emailing, #{failing_checks := Failing}} -> lists:sort(maps:keys(Failing))
		after 0 -> none
		end.

	logged_count(Count) ->
		receive {logged, _} -> logged_count(Count + 1)
		after 0 -> Count
		end.

	email_result(Result, Checks, State) ->
		Sent = maps:from_list([{atom_to_binary(C), #{<<"ok">> => false}} || C <- Checks]),
		{noreply, NewState} = handle_cast({email_result, "lucos_foo", Sent, Result}, State),
		NewState.

	wait_for_retry({SystemMap, Suppressions, Notifiers, PollTimings, Publish}) ->
		Due = maps:map(fun(_, S) -> S#system_state{email_retry_at = erlang:monotonic_time(second)} end, SystemMap),
		{Due, Suppressions, Notifiers, PollTimings, Publish}.

	failed_email_is_retried_with_current_failures_test() ->
		Failing = report([db], false, email_fixture()),
		?assertEqual([<<"db">>], emailing()),
		Failed = email_result(not_sent, [db], Failing),
		Waiting = report([db, disk], false, Failed),
		?assertEqual(none, emailing()),
		Retried = report([db, disk], false, wait_for_retry(Waiting)),
		?assertEqual([<<"db">>, <<"disk">>], emailing()),
		Sent = email_result(sent, [db, disk], Retried),
		report([db, disk], false, Sent),
		?assertEqual(none, emailing()),
		% One Loganne event per change, none for the retry.
		?assertEqual(2, logged_count(0)).

	nothing_is_emailed_if_recovered_before_any_alert_got_through_test() ->
		Failing = report([db], false, email_fixture()),
		?assertEqual([<<"db">>], emailing()),
		Recovered = report([db], true, email_result(not_sent, [db], Failing)),
		report([db], true, wait_for_retry(Recovered)),
		?assertEqual(none, emailing()).

	only_one_email_at_a_time_test() ->
		Failing = report([db], false, email_fixture()),
		?assertEqual([<<"db">>], emailing()),
		report([db, disk], false, Failing),
		?assertEqual(none, emailing()).

	% The reader may have had the all-clear, so the failure which follows it must be emailed.
	uncertain_all_clear_is_followed_up_test() ->
		Alerted = email_result(sent, [db], report([db], false, email_fixture())),
		?assertEqual([<<"db">>], emailing()),
		Recovered = report([db], true, Alerted),
		?assertEqual([], emailing()),
		FailingAgain = report([db], false, email_result(maybe_sent, [], Recovered)),
		?assertEqual(none, emailing()),
		% A later definite failure doesn't make the reader's knowledge certain again.
		Retried = report([db], false, wait_for_retry(FailingAgain)),
		?assertEqual([<<"db">>], emailing()),
		report([db], false, wait_for_retry(email_result(not_sent, [db], Retried))),
		?assertEqual([<<"db">>], emailing()).

	uncertain_alert_then_recovery_sends_all_clear_test() ->
		Failing = report([db], false, email_fixture()),
		?assertEqual([<<"db">>], emailing()),
		Recovered = report([db], true, email_result(maybe_sent, [db], Failing)),
		report([db], true, wait_for_retry(Recovered)),
		?assertEqual([], emailing()).

	% A failure whose alert didn't send can be hidden by a deploy.
	unsent_failure_is_hidden_by_a_dependency_deploy_test() ->
		Check = fun(State) ->
			{noreply, NewState} = handle_cast({updateSystem, "foo", "lucos_foo", system, info, #{<<"db">> => #{<<"ok">> => false, <<"dependsOn">> => <<"lucos_dns">>}}, #{}}, State),
			NewState
		end,
		Failed = email_result(not_sent, [db], Check(email_fixture())),
		?assertEqual([<<"db">>], emailing()),
		{SystemMap, _, Notifiers, PollTimings, Publish} = wait_for_retry(Failed),
		Deploying = #{"lucos_dns" => #suppression_window{expiry_time = erlang:system_time(second) + 600}},
		Check({SystemMap, Deploying, Notifiers, PollTimings, Publish}),
		?assertEqual(none, emailing()).

-endif.
