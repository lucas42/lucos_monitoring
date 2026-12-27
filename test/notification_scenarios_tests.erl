% NOTIFICATION SCENARIOS: what monitoring promises about emails.
%
%   A real outage always ends in a notification.
%   Monitoring stays quiet when it should.
%
% CHANGING OR DELETING A SCENARIO IS A BEHAVIOUR CHANGE (lucas42/lucos_monitoring#338).
% lucas42 must approve it on an issue BEFORE implementation starts. The issue says in
% plain words which behaviour changes and why. The PR must link to that issue, and the
% code reviewer checks that his approval is there. If the need only comes up during
% implementation, stop and take it to the issue first.
% Adding a scenario doesn't need his approval.
%
% Each scenario drives the real state server and checks which emails it sends.
% "report" is what a data source says about a system on one poll. A system's first
% report never sends anything, so each story starts with everything healthy.
-module(notification_scenarios_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("lucos_monitoring/src/monitoring_state.hrl").

% ── A real outage ends in a notification ────────────────────────────────────

% A check breaks while its system is deploying, and is still broken afterwards.
% You hear about it once the deploy has finished.
failure_during_a_deploy_which_outlasts_it_is_emailed_test() ->
	scenario(fun(M) ->
		report(M, "lucos_photos", info, [passing(<<"db">>)]),
		deploy_starts(M, "lucos_photos"),
		report(M, "lucos_photos", info, [failing(<<"db">>)]),
		?assertEqual([], emails(M)),
		deploy_finishes(M, "lucos_photos"),
		report(M, "lucos_photos", info, [failing(<<"db">>)]),
		?assertEqual([{"lucos_photos", [<<"db">>]}], emails(M))
	end).

% A deploy never says it has finished. After 10 minutes it stops hiding failures.
failure_under_a_deploy_which_never_finishes_is_emailed_test() ->
	scenario(fun(M) ->
		report(M, "lucos_photos", info, [passing(<<"db">>)]),
		deploy_starts(M, "lucos_photos"),
		report(M, "lucos_photos", info, [failing(<<"db">>)]),
		minutes_pass(M, 9),
		report(M, "lucos_photos", info, [failing(<<"db">>)]),
		?assertEqual([], emails(M)),
		minutes_pass(M, 2),
		report(M, "lucos_photos", info, [failing(<<"db">>)]),
		?assertEqual([{"lucos_photos", [<<"db">>]}], emails(M))
	end).

% lucos_time needs lucos_eolas, and breaks while lucos_eolas is deploying.
% It's hidden during the deploy, and emailed if still broken afterwards.
dependent_failure_starting_during_a_deploy_is_emailed_test() ->
	scenario(fun(M) ->
		report(M, "lucos_eolas", info, [passing(<<"db">>)]),
		report(M, "lucos_time", info, [passing(<<"eolas">>, needs(<<"lucos_eolas">>))]),
		deploy_starts(M, "lucos_eolas"),
		report(M, "lucos_time", info, [failing(<<"eolas">>, needs(<<"lucos_eolas">>))]),
		?assertEqual([], emails(M)),
		deploy_finishes(M, "lucos_eolas"),
		report(M, "lucos_time", info, [failing(<<"eolas">>, needs(<<"lucos_eolas">>))]),
		?assertEqual([{"lucos_time", [<<"eolas">>]}], emails(M))
	end).

% You've been told lucos_time is broken. While lucos_eolas deploys, it recovers and
% then breaks again. You get the all-clear, and then hear that it's broken again.
dependent_which_recovers_and_fails_again_during_a_deploy_is_emailed_test() ->
	scenario(fun(M) ->
		Check = needs(<<"lucos_eolas">>),
		report(M, "lucos_eolas", info, [passing(<<"db">>)]),
		report(M, "lucos_time", info, [passing(<<"eolas">>, Check)]),
		report(M, "lucos_time", info, [failing(<<"eolas">>, Check)]),
		?assertEqual([{"lucos_time", [<<"eolas">>]}], emails(M)),
		deploy_starts(M, "lucos_eolas"),
		report(M, "lucos_time", info, [passing(<<"eolas">>, Check)]),
		?assertEqual([{"lucos_time", []}], emails(M)),
		report(M, "lucos_time", info, [failing(<<"eolas">>, Check)]),
		?assertEqual([], emails(M)),
		deploy_finishes(M, "lucos_eolas"),
		report(M, "lucos_time", info, [failing(<<"eolas">>, Check)]),
		?assertEqual([{"lucos_time", [<<"eolas">>]}], emails(M))
	end).

% A system is deployed while one of its data sources has gone silent. A failure from
% another source is emailed once monitoring stops waiting, 5 minutes after the deploy.
deploy_while_a_data_source_is_silent_still_emails_other_failures_test() ->
	scenario(fun(M) ->
		report(M, "lucos_photos", info, [passing(<<"db">>)]),
		report(M, "lucos_photos", scheduled_jobs, [passing(<<"backup">>)]),
		deploy_starts(M, "lucos_photos"),
		deploy_finishes(M, "lucos_photos"),
		report(M, "lucos_photos", info, [failing(<<"db">>)]),
		?assertEqual([], emails(M)),
		minutes_pass(M, 6),
		report(M, "lucos_photos", info, [failing(<<"db">>)]),
		?assertEqual([{"lucos_photos", [<<"db">>]}], emails(M))
	end).

% A system stops answering at all, so monitoring can't tell whether it's healthy.
% The fifth unanswered poll in a row is emailed.
system_which_stays_unreachable_is_emailed_test() ->
	scenario(fun(M) ->
		NoAnswer = [unknown(<<"fetch-info">>, #{<<"failThreshold">> => 2})],
		report(M, "lucos_photos", info, [passing(<<"fetch-info">>)]),
		times(4, fun() -> report(M, "lucos_photos", info, NoAnswer) end),
		?assertEqual([], emails(M)),
		report(M, "lucos_photos", info, NoAnswer),
		?assertEqual([{"lucos_photos", [<<"fetch-info">>]}], emails(M))
	end).

% Monitoring can't read CI statuses from GitHub. It reports that as a check on
% itself, and the third failed read in a row is emailed.
ci_statuses_which_stay_unreadable_are_emailed_test() ->
	scenario(fun(M) ->
		Unreadable = [failing(<<"ci-status-source">>, #{<<"failThreshold">> => 3})],
		report(M, "lucos_monitoring", ci_status, [passing(<<"ci-status-source">>)]),
		times(2, fun() -> report(M, "lucos_monitoring", ci_status, Unreadable) end),
		?assertEqual([], emails(M)),
		report(M, "lucos_monitoring", ci_status, Unreadable),
		?assertEqual([{"lucos_monitoring", [<<"ci-status-source">>]}], emails(M))
	end).

% The email about a broken check fails to send. It's tried again within 6 minutes.
alert_email_which_fails_to_send_is_tried_again_test() ->
	scenario(1, fun(M) ->
		report(M, "lucos_photos", info, [passing(<<"db">>)]),
		report(M, "lucos_photos", info, [failing(<<"db">>)]),
		?assertEqual([{"lucos_photos", [<<"db">>]}], emails(M)),
		minutes_pass(M, 6),
		report(M, "lucos_photos", info, [failing(<<"db">>)]),
		?assertEqual([{"lucos_photos", [<<"db">>]}], emails(M))
	end).

% You've been told lucos_time is broken. While lucos_eolas deploys, another lucos_time
% check breaks. The email about it still lists the failure you already knew about.
known_failure_is_not_hidden_by_a_dependency_deploy_test() ->
	scenario(fun(M) ->
		Check = needs(<<"lucos_eolas">>),
		report(M, "lucos_eolas", info, [passing(<<"db">>)]),
		report(M, "lucos_time", info, [passing(<<"eolas">>, Check), passing(<<"db">>)]),
		report(M, "lucos_time", info, [failing(<<"eolas">>, Check), passing(<<"db">>)]),
		?assertEqual([{"lucos_time", [<<"eolas">>]}], emails(M)),
		deploy_starts(M, "lucos_eolas"),
		report(M, "lucos_time", info, [failing(<<"eolas">>, Check), failing(<<"db">>)]),
		?assertEqual([{"lucos_time", [<<"db">>, <<"eolas">>]}], emails(M))
	end).

% ── Monitoring stays quiet ──────────────────────────────────────────────────

% A check breaks and recovers while its system is deploying. Nothing is sent.
failure_which_recovers_within_a_deploy_is_not_emailed_test() ->
	scenario(fun(M) ->
		report(M, "lucos_photos", info, [passing(<<"db">>)]),
		deploy_starts(M, "lucos_photos"),
		report(M, "lucos_photos", info, [failing(<<"db">>)]),
		report(M, "lucos_photos", info, [passing(<<"db">>)]),
		deploy_finishes(M, "lucos_photos"),
		report(M, "lucos_photos", info, [passing(<<"db">>)]),
		?assertEqual([], emails(M))
	end).

% You've been told about a failure. Deploying that system doesn't tell you again.
known_failure_is_not_repeated_after_its_own_deploy_test() ->
	scenario(fun(M) ->
		report(M, "lucos_photos", info, [passing(<<"db">>)]),
		report(M, "lucos_photos", info, [failing(<<"db">>)]),
		?assertEqual([{"lucos_photos", [<<"db">>]}], emails(M)),
		deploy_starts(M, "lucos_photos"),
		report(M, "lucos_photos", info, [failing(<<"db">>)]),
		deploy_finishes(M, "lucos_photos"),
		report(M, "lucos_photos", info, [failing(<<"db">>)]),
		?assertEqual([], emails(M))
	end).

% You've been told lucos_time is broken. Deploying lucos_eolas, which it needs,
% doesn't tell you again.
known_failure_is_not_repeated_after_a_dependency_deploy_test() ->
	scenario(fun(M) ->
		Check = needs(<<"lucos_eolas">>),
		report(M, "lucos_eolas", info, [passing(<<"db">>)]),
		report(M, "lucos_time", info, [passing(<<"eolas">>, Check)]),
		report(M, "lucos_time", info, [failing(<<"eolas">>, Check)]),
		?assertEqual([{"lucos_time", [<<"eolas">>]}], emails(M)),
		deploy_starts(M, "lucos_eolas"),
		report(M, "lucos_time", info, [failing(<<"eolas">>, Check)]),
		deploy_finishes(M, "lucos_eolas"),
		report(M, "lucos_time", info, [failing(<<"eolas">>, Check)]),
		?assertEqual([], emails(M))
	end).

% You've been told lucos_time is broken. While lucos_eolas deploys, that check recovers
% but one needing lucos_eolas breaks. You aren't told all is well, and you hear about
% the new failure once the deploy has finished.
no_all_clear_is_sent_while_a_deploy_hides_a_failure_test() ->
	scenario(fun(M) ->
		Check = needs(<<"lucos_eolas">>),
		report(M, "lucos_eolas", info, [passing(<<"db">>)]),
		report(M, "lucos_time", info, [passing(<<"eolas">>, Check), passing(<<"db">>)]),
		report(M, "lucos_time", info, [passing(<<"eolas">>, Check), failing(<<"db">>)]),
		?assertEqual([{"lucos_time", [<<"db">>]}], emails(M)),
		deploy_starts(M, "lucos_eolas"),
		report(M, "lucos_time", info, [failing(<<"eolas">>, Check), passing(<<"db">>)]),
		?assertEqual([], emails(M)),
		deploy_finishes(M, "lucos_eolas"),
		report(M, "lucos_time", info, [failing(<<"eolas">>, Check), passing(<<"db">>)]),
		?assertEqual([{"lucos_time", [<<"eolas">>]}], emails(M))
	end).

% A check which needs two bad polls to count fails once, then passes. Nothing is sent.
single_blip_below_the_threshold_is_not_emailed_test() ->
	scenario(fun(M) ->
		Twice = #{<<"failThreshold">> => 2},
		report(M, "lucos_photos", info, [passing(<<"fetch-info">>, Twice)]),
		report(M, "lucos_photos", info, [failing(<<"fetch-info">>, Twice)]),
		report(M, "lucos_photos", info, [passing(<<"fetch-info">>, Twice)]),
		?assertEqual([], emails(M))
	end).

% ── The steps used in the stories ───────────────────────────────────────────

% Runs a story against a fresh state server, whose emails all arrive successfully
% unless the story says how many of the first ones fail to send.
scenario(Story) ->
	scenario(0, Story).

scenario(FailedSends, Story) ->
	Test = self(),
	Sends = counters:new(1, []),
	Email = fun(Notification = #{system := System, failing_checks := Failing}) ->
		Test ! {email, self(), Notification},
		% This runs inside the server, so the result is queued ahead of the next step.
		counters:add(Sends, 1, 1),
		Result = case counters:get(Sends, 1) > FailedSends of
			true -> sent;
			false -> not_sent
		end,
		gen_server:cast(self(), {email_result, System, Failing, Result})
	end,
	{ok, Server} = monitoring_state_server:start_link([{email, Email}], fun(_) -> ok end),
	try Story(Server)
	after gen_server:stop(Server)
	end.

report(Server, System, Source, Checks) ->
	gen_server:cast(Server, {updateSystem, System ++ ".example", System, system, Source, maps:from_list(Checks), #{}}).

deploy_starts(Server, System) ->
	ok = gen_server:call(Server, {suppress, System}).

deploy_finishes(Server, System) ->
	ok = gen_server:call(Server, {unsuppress, System}).

passing(Name) -> passing(Name, #{}).
passing(Name, Extra) -> {Name, Extra#{<<"ok">> => true}}.
failing(Name) -> failing(Name, #{}).
failing(Name, Extra) -> {Name, Extra#{<<"ok">> => false}}.
unknown(Name, Extra) -> {Name, Extra#{<<"ok">> => unknown}}.
needs(System) -> #{<<"dependsOn">> => System}.

times(Count, Step) ->
	lists:foreach(fun(_) -> Step() end, lists:seq(1, Count)).

% The emails sent since this was last asked, as {System, failing checks}.
% An empty list of checks is an all-clear.
emails(Server) ->
	% Waits for the server to have handled everything reported so far.
	_ = gen_server:call(Server, {fetch, all}),
	collect_emails(Server).

collect_emails(Server) ->
	receive {email, Server, #{system := System, failing_checks := Failing}} ->
		[{System, lists:sort(maps:keys(Failing))} | collect_emails(Server)]
	after 0 -> []
	end.

% Rather than waiting, brings every deadline the server holds closer.
minutes_pass(Server, Minutes) ->
	Seconds = Minutes * 60,
	sys:replace_state(Server, fun({Systems, Suppressions, Notifiers, PollTimings, Publish}) ->
		Earlier = maps:map(fun
			(_, Window = #suppression_window{expiry_time = Expiry}) ->
				Window#suppression_window{expiry_time = Expiry - Seconds};
			(_, Pending = #pending_verification{deadline = Deadline}) ->
				Pending#pending_verification{deadline = Deadline - Seconds}
		end, Suppressions),
		Retrying = maps:map(fun
			(_, State = #system_state{email_retry_at = undefined}) -> State;
			(_, State = #system_state{email_retry_at = RetryAt}) ->
				State#system_state{email_retry_at = RetryAt - Seconds}
		end, Systems),
		{Retrying, Earlier, Notifiers, PollTimings, Publish}
	end).
