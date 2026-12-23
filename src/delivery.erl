% Runs a notifier in its own process, so the state server never waits on delivery (#312).
% One process per notifier, so each delivers its notifications in the order they were sent.
-module(delivery).
-export([start/1, reporting/1]).

% Returns a notifier which queues the notification and returns straight away.
start(NotifyFn) ->
	Worker = spawn(fun() ->
		% gen_smtp links its send process to us; a crash there mustn't end the queue.
		process_flag(trap_exit, true),
		loop(NotifyFn)
	end),
	fun(Notification) ->
		Worker ! {deliver, Notification},
		ok
	end.

% Returns a sender which runs SendFn in a new process and casts its result back to the
% caller, which must be a gen_server. Anything but a clear answer is maybe_sent.
reporting(SendFn) ->
	fun(Notification = #{system := System, failing_checks := Failing}) ->
		Server = self(),
		spawn(fun() ->
			Result = try SendFn(Notification)
			catch ExClass:ExReason ->
				logger:error("Sending email failed for ~p: ~p ~p", [System, ExClass, ExReason]),
				maybe_sent
			end,
			gen_server:cast(Server, {email_result, System, Failing, Result})
		end),
		ok
	end.

loop(NotifyFn) ->
	receive
		{deliver, Notification = #{host := Host, system := System}} ->
			try NotifyFn(Notification)
			catch ExClass:ExReason ->
				logger:error("Notify failed for ~p on ~p: ~p ~p", [System, Host, ExClass, ExReason])
			end;
		{'EXIT', _, normal} ->
			ok;
		{'EXIT', _, Reason} ->
			logger:error("Notification delivery process crashed: ~p", [Reason])
	end,
	loop(NotifyFn).

-ifdef(TEST).
	-include_lib("eunit/include/eunit.hrl").

	notification(System) ->
		#{host => "foo.example.com", system => System}.

	% Reports each delivery, then holds the first one until released.
	stuck_notifier(TestPid) ->
		fun(#{system := System}) ->
			TestPid ! {delivering, self(), System},
			case System of
				"first" -> receive release -> ok end;
				_ -> ok
			end
		end.

	next_delivery() ->
		receive {delivering, Worker, System} -> {Worker, System}
		after 1000 -> timeout
		end.

	delivers_in_order_without_blocking_the_sender_test() ->
		Notify = start(stuck_notifier(self())),
		ok = Notify(notification("first")),
		ok = Notify(notification("second")),
		{Worker, "first"} = next_delivery(),
		?assertEqual(nothing, receive {delivering, _, _} -> overtaken after 100 -> nothing end),
		Worker ! release,
		?assertEqual({Worker, "second"}, next_delivery()).

	survives_errors_and_linked_crashes_test() ->
		TestPid = self(),
		Notify = start(fun(#{system := System}) ->
			TestPid ! {delivering, self(), System},
			case System of
				"error" -> erlang:error(boom);
				"crash" -> spawn_link(fun() -> exit(boom) end);
				_ -> ok
			end
		end),
		ok = Notify(notification("error")),
		ok = Notify(notification("crash")),
		ok = Notify(notification("after")),
		{Worker, "error"} = next_delivery(),
		?assertEqual({Worker, "crash"}, next_delivery()),
		?assertEqual({Worker, "after"}, next_delivery()).

	state_server_answers_reads_while_delivery_is_stuck_test() ->
		TestPid = self(),
		Stuck = start(fun(_) -> TestPid ! stuck, timer:sleep(30000) end),
		{ok, StatePid} = monitoring_state_server:start_link([Stuck], fun(_) -> ok end),
		Report = fun(Ok) ->
			gen_server:cast(StatePid, {updateSystem, "foo.example.com", "lucos_foo", system, info, #{<<"db">> => #{<<"ok">> => Ok}}, #{}})
		end,
		Report(true),
		Report(false),
		receive stuck -> ok after 1000 -> erlang:error(no_alert_sent) end,
		?assertMatch([_], gen_server:call(StatePid, {fetch, all}, 100)),
		gen_server:stop(StatePid).

	reporting_casts_the_result_or_maybe_sent_test() ->
		Report = fun(SendFn) ->
			ok = (reporting(SendFn))(#{system => "lucos_foo", failing_checks => #{}}),
			receive {'$gen_cast', Cast} -> Cast after 1000 -> timeout end
		end,
		?assertEqual({email_result, "lucos_foo", #{}, sent}, Report(fun(_) -> sent end)),
		?assertEqual({email_result, "lucos_foo", #{}, maybe_sent}, Report(fun(_) -> erlang:error(boom) end)).

-endif.
