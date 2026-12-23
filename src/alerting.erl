-module(alerting).
-export([systemExists/2, collect_active_sources/2, state_change/3, email_news/2, send_email/3]).
-include("monitoring_state.hrl").

systemExists(System, SystemMap) ->
	maps:is_key(System, SystemMap).

% Returns the set of source keys that have reported for a given system,
% across all hosts. Used to build the PendingSources set on unsuppress.
collect_active_sources(System, SystemMap) ->
	maps:fold(fun
		(S, #system_state{source_checks_map = SourceChecksMap}, Acc) when S =:= System ->
			sets:union(Acc, sets:from_list(maps:keys(SourceChecksMap)));
		(_, _, Acc) -> Acc
	end, sets:new([{version, 2}]), SystemMap).

% Returns true when the system has an expired suppression window in SuppressionMap
% (ExpiryTime =< now). Returns false for undefined or pending_verification entries.
windowExpired(System, SuppressionMap) ->
	case maps:get(System, SuppressionMap, undefined) of
		#suppression_window{expiry_time = ExpiryTime} ->
			erlang:system_time(second) >= ExpiryTime;
		_ ->
			false
	end.

% Calls every notifier in Notifiers, catching any errors so a single
% failing notifier cannot prevent the others from running.
%
% Notification is a map carrying everything a notifier needs to emit one event:
% host, system, failing_checks, was_failing, suppressed, metrics.
notify_all(Notification, Notifiers) ->
	#{host := Host, system := System} = Notification,
	lists:foreach(fun(NotifyFn) ->
		try NotifyFn(Notification)
		catch ExClass:ExReason ->
			logger:error("Notify failed for ~p on ~p: ~p ~p", [System, Host, ExClass, ExReason])
		end
	end, [NotifyFn || NotifyFn <- Notifiers, is_function(NotifyFn)]).

% Decides what to say about a system after one of its sources reports, by comparing
% what's failing with what the last email said was failing. See ADR-0005.
%
% SystemContext: host, system, source (the one which just reported), current_checks,
% was_failing (failing checks before this report), metrics and last_told (what
% this channel was last told is failing).
% Returns {NewSuppressionMap, NewLastTold}.
state_change(SystemContext = #{system := System}, SuppressionMap, Notifiers) ->
	Now = erlang:system_time(second),
	case maps:get(System, SuppressionMap, undefined) of
		undefined ->
			compare_with_last_email(SystemContext, SuppressionMap, Notifiers);
		#suppression_window{} ->
			case windowExpired(System, SuppressionMap) of
				false ->
					% Deploying: no email, but record new failures we haven't emailed about.
					#{current_checks := Checks, last_told := Emailed} = SystemContext,
					Hidden = maps:without(maps:keys(Emailed), check_normalisation:failingChecks(Checks)),
					record_hidden(Hidden, SystemContext, Notifiers),
					{SuppressionMap, Emailed};
				true ->
					logger:error("Suppression window for ~p expired without being cleared - deploy may have taken longer than 10 minutes", [System]),
					compare_with_last_email(SystemContext, maps:remove(System, SuppressionMap), Notifiers)
			end;
		#pending_verification{sources = Sources, deadline = Deadline} = Pending ->
			Remaining = sets:del_element(maps:get(source, SystemContext), Sources),
			case sets:size(Remaining) =:= 0 orelse Now >= Deadline of
				true ->
					compare_with_last_email(SystemContext, maps:remove(System, SuppressionMap), Notifiers);
				false ->
					{Hidden, _} = split_hidden(SystemContext, SuppressionMap),
					record_hidden(Hidden, SystemContext, Notifiers),
					StillPending = Pending#pending_verification{sources = Remaining},
					{maps:put(System, StillPending, SuppressionMap), maps:get(last_told, SystemContext)}
			end
	end.

% Splits failing checks into {Hidden, Visible}. A failure is hidden if something it
% depends on is deploying, unless we've already emailed about it.
split_hidden(#{system := System, current_checks := Checks, last_told := Emailed}, SuppressionMap) ->
	maps:fold(fun(Key, Check, {HiddenAcc, VisibleAcc}) ->
		case not maps:is_key(Key, Emailed)
				andalso depends_on:is_dependency_suppressed(Check, System, SuppressionMap) of
			true -> {HiddenAcc#{Key => Check}, VisibleAcc};
			false -> {HiddenAcc, VisibleAcc#{Key => Check}}
		end
	end, {#{}, #{}}, check_normalisation:failingChecks(Checks)).

compare_with_last_email(SystemContext, SuppressionMap, Notifiers) ->
	#{host := Host, system := System, last_told := Emailed} = SystemContext,
	{Hidden, Visible} = split_hidden(SystemContext, SuppressionMap),
	record_hidden(Hidden, SystemContext, Notifiers),
	case is_news(Visible, Hidden, Emailed, false) of
		false ->
			{SuppressionMap, Emailed};
		true ->
			logger:notice("Failing checks for ~p on ~p have changed", [System, Host]),
			notify(SystemContext, Visible, false, Notifiers),
			{SuppressionMap, Visible}
	end.

is_news(Visible, Hidden, LastTold, Uncertain) ->
	Changed = Uncertain orelse lists:sort(maps:keys(Visible)) =/= lists:sort(maps:keys(LastTold)),
	% Never send an all-clear while a failure is hidden.
	UnsafeAllClear = map_size(Visible) =:= 0 andalso map_size(Hidden) > 0,
	Changed andalso not UnsafeAllClear.

% Whether an email is due, given the SuppressionMap which state_change returned.
% A system still in it is deploying or waiting for results, so says nothing.
email_news(SystemContext = #{system := System, uncertain := Uncertain, last_told := LastTold}, SuppressionMap) ->
	case maps:is_key(System, SuppressionMap) of
		true -> none;
		false ->
			{Hidden, Visible} = split_hidden(SystemContext, SuppressionMap),
			case is_news(Visible, Hidden, LastTold, Uncertain) of
				true -> {send, Visible};
				false -> none
			end
	end.

send_email(SystemContext, Failing, SendFn) ->
	logger:notice("Failing checks for ~p differ from the last email", [maps:get(system, SystemContext)]),
	#{host := Host, system := System, metrics := Metrics, last_told := LastTold} = SystemContext,
	SendFn(#{
		host => Host,
		system => System,
		failing_checks => Failing,
		was_failing => LastTold,
		suppressed => false,
		metrics => Metrics
	}).

% Records hidden failures, once each time a new one appears.
record_hidden(Hidden, SystemContext = #{system := System, was_failing := WasFailing}, Notifiers) ->
	case map_size(maps:without(maps:keys(WasFailing), Hidden)) of
		0 -> ok;
		_ ->
			logger:notice("Alert suppressed for ~p: ~p", [System, maps:keys(Hidden)]),
			notify(SystemContext, Hidden, true, Notifiers)
	end.

% An all-clear carries the checks from the last email as was_failing.
notify(#{host := Host, system := System, metrics := Metrics, last_told := Emailed}, Failing, Suppressed, Notifiers) ->
	notify_all(#{
		host => Host,
		system => System,
		failing_checks => Failing,
		was_failing => Emailed,
		suppressed => Suppressed,
		metrics => Metrics
	}, Notifiers).

-ifdef(TEST).
	-include_lib("eunit/include/eunit.hrl").

	systemExists_test() ->
		SystemMap = #{
			"lucos_foo" => #system_state{host="host1.example.com", system_type=system},
			"lucos_bar" => #system_state{host="host2.example.com", system_type=host}
		},
		?assertEqual(true, systemExists("lucos_foo", SystemMap)),
		?assertEqual(true, systemExists("lucos_bar", SystemMap)),
		?assertEqual(false, systemExists("lucos_missing", SystemMap)),
		?assertEqual(false, systemExists("lucos_foo", #{})).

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

	% When all failing checks have an active dependsOn suppression, no alert email is sent.
	state_change_all_dep_suppressed_test() ->
		FutureExpiry = erlang:system_time(second) + 600,
		SuppressionMap = #{"lucos_eolas" => #suppression_window{expiry_time = FutureExpiry}},
		SystemChecks = #{
			<<"eolas">> => #{<<"ok">> => false, <<"dependsOn">> => <<"lucos_eolas">>, <<"consecutiveFailsCount">> => 0, <<"consecutiveUnknownsCount">> => 0}
		},
		Notifier = recording_notifier(self()),
		drain_notifications(),
		state_change(#{host => "host1.example.com", system => "lucos_time",
		               current_checks => SystemChecks, was_failing => #{}, metrics => #{}, last_told => #{}},
		             SuppressionMap, [Notifier]),
		receive
			{notified, #{host := "host1.example.com", system := "lucos_time", suppressed := true}} ->
				ok  % Suppressed alert — correct
		after 100 ->
			?assert(false, "Expected suppressed notification")
		end.

	% When only some checks are dep-suppressed, the non-suppressed ones still alert.
	state_change_partial_dep_suppressed_test() ->
		FutureExpiry = erlang:system_time(second) + 600,
		SuppressionMap = #{"lucos_eolas" => #suppression_window{expiry_time = FutureExpiry}},
		SystemChecks = #{
			<<"eolas">> => #{<<"ok">> => false, <<"dependsOn">> => <<"lucos_eolas">>, <<"consecutiveFailsCount">> => 0, <<"consecutiveUnknownsCount">> => 0},
			<<"db">> => #{<<"ok">> => false, <<"consecutiveFailsCount">> => 0, <<"consecutiveUnknownsCount">> => 0}
		},
		Notifier = recording_notifier(self()),
		drain_notifications(),
		state_change(#{host => "host1.example.com", system => "lucos_time",
		               current_checks => SystemChecks, was_failing => #{}, metrics => #{}, last_told => #{}},
		             SuppressionMap, [Notifier]),
		receive
			{notified, #{host := "host1.example.com", system := "lucos_time", failing_checks := FailingNow, suppressed := false}} ->
				% Only db should alert, not eolas
				?assert(maps:is_key(<<"db">>, FailingNow)),
				?assertNot(maps:is_key(<<"eolas">>, FailingNow))
		after 100 ->
			?assert(false, "Expected alert on non-dep-suppressed checks")
		end.

	% A failure we've already emailed about sends nothing during the system's own deploy.
	state_change_pre_existing_alerts_unsuppressed_test() ->
		FutureExpiry = erlang:system_time(second) + 600,
		SuppressionMap = #{"lucos_backups" => #suppression_window{expiry_time = FutureExpiry}},
		SystemChecks = #{<<"host-tracking-failures">> => #{<<"ok">> => false, <<"consecutiveFailsCount">> => 1, <<"consecutiveUnknownsCount">> => 0}},
		Notifier = recording_notifier(self()),
		drain_notifications(),
		state_change(#{host => "host1", system => "lucos_backups",
		               current_checks => SystemChecks, was_failing => SystemChecks, metrics => #{}, last_told => SystemChecks},
		             SuppressionMap, [Notifier]),
		?assertEqual([], collect_notifications(1, [])).

	% state_change: only-newly-failing during active window → Suppressed=true (deploy churn).
	state_change_newly_failing_during_window_suppressed_test() ->
		FutureExpiry = erlang:system_time(second) + 600,
		SuppressionMap = #{"lucos_foo" => #suppression_window{expiry_time = FutureExpiry}},
		SystemChecks = #{<<"new-failure">> => #{<<"ok">> => false, <<"consecutiveFailsCount">> => 1, <<"consecutiveUnknownsCount">> => 0}},
		Notifier = recording_notifier(self()),
		drain_notifications(),
		state_change(#{host => "host1", system => "lucos_foo",
		               current_checks => SystemChecks, was_failing => #{}, metrics => #{}, last_told => #{}},
		             SuppressionMap, [Notifier]),
		receive
			{notified, #{host := "host1", system := "lucos_foo", failing_checks := FailingNow, suppressed := true}} ->
				?assert(maps:is_key(<<"new-failure">>, FailingNow))
		after 100 ->
			?assert(false, "Expected suppressed alert for newly-failing check")
		end.

	% During its own deploy, only the failure we haven't emailed about is recorded, as hidden.
	state_change_partitions_pre_existing_and_newly_failing_test() ->
		FutureExpiry = erlang:system_time(second) + 600,
		SuppressionMap = #{"lucos_foo" => #suppression_window{expiry_time = FutureExpiry}},
		Failing = #{<<"ok">> => false, <<"consecutiveFailsCount">> => 1, <<"consecutiveUnknownsCount">> => 0},
		Old = #{<<"old-failure">> => Failing},
		Notifier = recording_notifier(self()),
		drain_notifications(),
		state_change(#{host => "host1", system => "lucos_foo",
		               current_checks => Old#{<<"new-failure">> => Failing}, was_failing => Old, metrics => #{}, last_told => Old},
		             SuppressionMap, [Notifier]),
		[{notified, #{failing_checks := Hidden, suppressed := true}}] = collect_notifications(2, []),
		?assertEqual([<<"new-failure">>], maps:keys(Hidden)).

	% Helper: collect N notifications from the test process mailbox, in order received.
	collect_notifications(0, Acc) ->
		lists:reverse(Acc);
	collect_notifications(N, Acc) ->
		receive
			{notified, _} = Msg -> collect_notifications(N - 1, [Msg | Acc])
		after 100 ->
			lists:reverse(Acc)
		end.

	% windowExpired: active window (ExpiryTime in future) → false
	window_expired_active_test() ->
		FutureExpiry = erlang:system_time(second) + 600,
		SuppressionMap = #{"lucos_foo" => #suppression_window{expiry_time = FutureExpiry}},
		?assertEqual(false, windowExpired("lucos_foo", SuppressionMap)).

	% windowExpired: expired window (ExpiryTime in past) → true
	window_expired_past_test() ->
		PastExpiry = erlang:system_time(second) - 1,
		SuppressionMap = #{"lucos_foo" => #suppression_window{expiry_time = PastExpiry}},
		?assertEqual(true, windowExpired("lucos_foo", SuppressionMap)).

	% windowExpired: no entry in SuppressionMap → false
	window_expired_not_in_map_test() ->
		?assertEqual(false, windowExpired("lucos_foo", #{})).

	% windowExpired: pending_verification entry → false (suppression was lifted, not expired)
	window_expired_pending_verification_test() ->
		PendingSources = sets:from_list([info], [{version, 2}]),
		SuppressionMap = #{"lucos_foo" => #pending_verification{sources = PendingSources}},
		?assertEqual(false, windowExpired("lucos_foo", SuppressionMap)).
-endif.
