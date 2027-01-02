-module(loganne).
-export([notify/1, notify_startup/0, require_config/0]).
-ifdef(TEST).
-export([log/2]).
-endif.

% Raises an error naming the first missing variable, to stop startup.
require_config() ->
	require("KEY_LUCOS_LOGANNE", key()),
	require("LOGANNE_ENDPOINT", endpoint()).

require(Name, "") -> error(Name ++ " environment variable not set");
require(_Name, _Value) -> ok.

% Surrounding whitespace isn't valid in a header
key() -> string:trim(os:getenv("KEY_LUCOS_LOGANNE", "")).
endpoint() -> string:trim(os:getenv("LOGANNE_ENDPOINT", "")).

notify_startup() ->
	Host = os:getenv("APP_ORIGIN", os:getenv("SYSTEM", "lucos_monitoring")),
	HumanReadable = "lucos_monitoring restarted on " ++ Host,
	AppOrigin = os:getenv("APP_ORIGIN", ""),
	emit_event("monitoringSelfRestart", HumanReadable, AppOrigin, undefined, undefined).

% Emits one monitoring event to loganne. The Notification map carries the
% fields the event needs:
%   host             — hostname (may be "" for components without a domain)
%   system           — system id (string or 'unknown' atom)
%   failing_checks   — checks currently failing; non-empty drives alert events
%   was_failing      — checks that were failing in the prior state; populates
%                      the failingChecks payload on recovery events
%   suppressed       — whether the alert is suppressed (deploy window)
%   metrics          — system metrics (unused by loganne; carried for symmetry
%                      with other notifiers)
notify(#{host := Host, system := System, failing_checks := FailingChecks,
         was_failing := WasFailing, suppressed := Suppressed}) ->
	{EventType, HumanReadable, RelevantChecks, Level} = buildEvent(Host, System, FailingChecks, WasFailing, Suppressed),
	AppOrigin = os:getenv("APP_ORIGIN", ""),
	% Use the system ID for the anchor; host-based anchor was broken for components without a domain.
	SystemStr = case System of unknown -> "unknown"; _ -> System end,
	Url = AppOrigin ++ "/#system-" ++ SystemStr,
	emit_event(EventType, HumanReadable, Url, SystemStr, RelevantChecks, Level).

buildEvent(Host, System, FailingChecks, WasFailing, Suppressed) ->
	SystemStr = case System of
		unknown -> "unknown";
		_ -> System
	end,
	SystemTitle = lists:flatten(re:replace(SystemStr, "_", " ", [global, {return, list}])),
	% Include host in parentheses only when set (components may have no domain).
	HostSuffix = case Host of "" -> ""; _ -> " (" ++ Host ++ ")" end,
	case {maps:size(FailingChecks), Suppressed} of
		{0, _} ->
			{"monitoringRecovery", "All checks healthy on " ++ SystemTitle ++ HostSuffix, WasFailing, "routine"};
		{FailCount, true} ->
			FailNames = string:join([binary_to_list(K) || K <- maps:keys(FailingChecks)], ", "),
			{"monitoringAlertSuppressed", integer_to_list(FailCount) ++ " failing " ++ plural_checks(FailCount) ++ " on " ++ SystemTitle ++ HostSuffix ++ ": " ++ FailNames ++ " (suppressed during deploy window)", FailingChecks, "detail"};
		{FailCount, false} ->
			FailNames = string:join([binary_to_list(K) || K <- maps:keys(FailingChecks)], ", "),
			{"monitoringAlert", integer_to_list(FailCount) ++ " failing " ++ plural_checks(FailCount) ++ " on " ++ SystemTitle ++ HostSuffix ++ ": " ++ FailNames, FailingChecks, "routine"}
	end.

plural_checks(1) -> "check";
plural_checks(_) -> "checks".

% Builds the JSON `failingChecks` array from a map of check_name => check_map.
% Each entry carries the check id, its `debug` string (the per-failure-mode
% signal — timeout reason, HTTP status, exception message), and the static
% `techDetail`. Missing fields default to empty binary.
build_failing_checks_array(ChecksMap) ->
	maps:fold(fun(CheckId, Check, Acc) ->
		Entry = #{
			<<"check">> => CheckId,
			<<"debug">> => maps:get(<<"debug">>, Check, <<>>),
			<<"techDetail">> => maps:get(<<"techDetail">>, Check, <<>>)
		},
		[Entry | Acc]
	end, [], ChecksMap).

% Some of httpc's error reasons hold the whole request, and so the key
safe_reason(Reason) when is_atom(Reason) -> Reason;
safe_reason({failed_connect, _} = Reason) -> Reason;
safe_reason({Tag, _}) when is_atom(Tag) -> Tag;
safe_reason(_) -> unknown.

% emit_event/5 — convenience wrapper for events with no explicit level
% (monitoringSelfRestart). Defaults level to "routine". Pass System=undefined
% and RelevantChecks=undefined to omit those fields from the payload.
emit_event(EventType, HumanReadable, Url, SystemStr, RelevantChecks) ->
	emit_event(EventType, HumanReadable, Url, SystemStr, RelevantChecks, "routine").

% emit_event/6 — full form.  Level is a string (e.g. "routine", "detail")
% and is always included in the payload.
emit_event(EventType, HumanReadable, Url, SystemStr, RelevantChecks, Level) ->
	Endpoint = endpoint(),
	BaseBody = #{
		<<"source">> => <<"lucos_monitoring">>,
		<<"type">> => list_to_binary(EventType),
		<<"humanReadable">> => list_to_binary(HumanReadable),
		<<"url">> => list_to_binary(Url),
		<<"level">> => list_to_binary(Level)
	},
	BodyWithSystem = case SystemStr of
		undefined -> BaseBody;
		_ -> maps:put(<<"system">>, list_to_binary(SystemStr), BaseBody)
	end,
	FullBody = case RelevantChecks of
		undefined -> BodyWithSystem;
		_ -> maps:put(<<"failingChecks">>, build_failing_checks_array(RelevantChecks), BodyWithSystem)
	end,
	Body = jiffy:encode(FullBody),
	Headers = [{"User-Agent", os:getenv("SYSTEM", "")}, {"Authorization", "Bearer " ++ key()}],
	Request = {Endpoint, Headers, "application/json", Body},
	% A redirect isn't followed, so the key only goes to the configured endpoint
	try httpc:request(post, Request, [{timeout, timer:seconds(5)}, {autoredirect, false}], []) of
		{ok, {{_, StatusCode, _}, _, _}} when StatusCode >= 200, StatusCode < 300 ->
			logger:info("Loganne event ~p sent successfully to ~p", [EventType, Endpoint]);
		{ok, {{_, StatusCode, _}, _, ResponseBody}} ->
			logger:error("Loganne returned ~p posting ~p to ~p: ~p", [StatusCode, EventType, Endpoint, ResponseBody]),
			ok;
		{error, Reason} ->
			logger:error("Failed to emit Loganne event ~p to ~p: ~p", [EventType, Endpoint, safe_reason(Reason)]),
			ok
	catch
		ExClass:_ ->
			% The reason can include the request, and so the key
			logger:error("Exception emitting Loganne event ~p to ~p: ~p", [EventType, Endpoint, ExClass]),
			ok
	end.


-ifdef(TEST).
	-include_lib("eunit/include/eunit.hrl").

	require_config_test() ->
		os:unsetenv("KEY_LUCOS_LOGANNE"),
		os:unsetenv("LOGANNE_ENDPOINT"),
		?assertError("KEY_LUCOS_LOGANNE environment variable not set", require_config()),
		os:putenv("KEY_LUCOS_LOGANNE", " \n"),
		?assertError("KEY_LUCOS_LOGANNE environment variable not set", require_config()),
		os:putenv("KEY_LUCOS_LOGANNE", "test-key"),
		?assertError("LOGANNE_ENDPOINT environment variable not set", require_config()),
		os:putenv("LOGANNE_ENDPOINT", " \n"),
		?assertError("LOGANNE_ENDPOINT environment variable not set", require_config()),
		os:putenv("LOGANNE_ENDPOINT", "http://127.0.0.1:1/events"),
		?assertEqual(ok, require_config()),
		os:unsetenv("KEY_LUCOS_LOGANNE"),
		os:unsetenv("LOGANNE_ENDPOINT").

	% Sends one event to a local server which answers with Status, returning the request it got
	send_to_local_server(Status) ->
		send_to_local_server(Status, fun() -> emit_event("monitoringAlert", "Some alert", "https://monitoring.example", "lucos_foo", #{}) end).

	send_to_local_server(Status, Send) ->
		{ok, _} = application:ensure_all_started(inets),
		{ok, Listen} = gen_tcp:listen(0, [binary, {active, false}, {ip, {127,0,0,1}}]),
		{ok, Port} = inet:port(Listen),
		Test = self(),
		spawn_link(fun() ->
			{ok, Socket} = gen_tcp:accept(Listen, 2000),
			{ok, Request} = gen_tcp:recv(Socket, 0, 2000),
			ok = gen_tcp:send(Socket, "HTTP/1.1 " ++ Status ++ "\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"),
			gen_tcp:close(Socket),
			Test ! {request, binary_to_list(Request)}
		end),
		os:putenv("LOGANNE_ENDPOINT", "http://127.0.0.1:" ++ integer_to_list(Port) ++ "/events"),
		os:putenv("KEY_LUCOS_LOGANNE", "test-key\n"),
		ok = Send(),
		os:unsetenv("LOGANNE_ENDPOINT"),
		os:unsetenv("KEY_LUCOS_LOGANNE"),
		gen_tcp:close(Listen),
		receive {request, Request} -> Request after 2000 -> error(no_request) end.

	% Used as a logger handler, to pass log messages to the test
	log(#{msg := {Format, Args}}, #{config := Test}) when is_list(Args) ->
		Test ! {logged, lists:flatten(io_lib:format(Format, Args))};
	log(_, _) -> ok.

	key_is_sent_test() ->
		Request = send_to_local_server("202 Accepted"),
		?assert(string:str(string:lowercase(Request), "authorization: bearer test-key\r\n") > 0).

	rejected_event_is_logged_without_the_key_test() ->
		ok = logger:add_handler(loganne_test, ?MODULE, #{config => self(), level => error}),
		send_to_local_server("401 Unauthorized"),
		Logged = receive {logged, Message} -> Message after 2000 -> error(nothing_logged) end,
		ok = logger:remove_handler(loganne_test),
		?assert(string:str(Logged, "401") > 0),
		?assert(string:str(Logged, "monitoringAlert") > 0),
		?assertEqual(0, string:str(Logged, "test-key")).

	safe_reason_drops_anything_which_could_hold_the_request_test() ->
		Request = {request, [{"Authorization", "Bearer test-key"}]},
		?assertEqual(shutdown, safe_reason({shutdown, {{error, function_clause}, [Request]}})),
		?assertEqual(unknown, safe_reason({Request, crashed, now})),
		?assertEqual(timeout, safe_reason(timeout)),
		?assertEqual({failed_connect, econnrefused}, safe_reason({failed_connect, econnrefused})).

	buildEvent_test() ->
		%% Recovery: no failing checks (host present — shown in parentheses).
		%% WasFailing is the relevant-checks payload for recoveries.
		WasFailing = #{<<"ci">> => #{<<"ok">> => false, <<"debug">> => <<"Workflow failed">>}},
		?assertEqual(
			{"monitoringRecovery", "All checks healthy on lucos foo (foo.example.com)", WasFailing, "routine"},
			buildEvent("foo.example.com", "lucos_foo", #{}, WasFailing, false)
		),
		%% Recovery during suppression window still uses monitoringRecovery
		?assertEqual(
			{"monitoringRecovery", "All checks healthy on lucos foo (foo.example.com)", WasFailing, "routine"},
			buildEvent("foo.example.com", "lucos_foo", #{}, WasFailing, true)
		),
		%% Alert: one failing check, not suppressed — level is "routine"
		FailingCheck = #{<<"ci">> => #{<<"ok">> => false}},
		?assertEqual(
			{"monitoringAlert", "1 failing check on lucos foo (foo.example.com): ci", FailingCheck, "routine"},
			buildEvent("foo.example.com", "lucos_foo", FailingCheck, #{}, false)
		),
		%% Alert: one failing check, suppressed — level is "detail"
		?assertEqual(
			{"monitoringAlertSuppressed", "1 failing check on lucos foo (foo.example.com): ci (suppressed during deploy window)", FailingCheck, "detail"},
			buildEvent("foo.example.com", "lucos_foo", FailingCheck, #{}, true)
		).

	buildEvent_no_host_test() ->
		%% Components with no domain: host suffix is omitted from human-readable strings
		?assertEqual(
			{"monitoringRecovery", "All checks healthy on lucos component", #{}, "routine"},
			buildEvent("", "lucos_component", #{}, #{}, false)
		),
		FailingCheck = #{<<"ci">> => #{<<"ok">> => false}},
		?assertEqual(
			{"monitoringAlert", "1 failing check on lucos component: ci", FailingCheck, "routine"},
			buildEvent("", "lucos_component", FailingCheck, #{}, false)
		),
		?assertEqual(
			{"monitoringAlertSuppressed", "1 failing check on lucos component: ci (suppressed during deploy window)", FailingCheck, "detail"},
			buildEvent("", "lucos_component", FailingCheck, #{}, true)
		).

	plural_checks_test() ->
		%% Singular for FailCount = 1
		?assertEqual("check", plural_checks(1)),
		%% Plural for FailCount = 2
		?assertEqual("checks", plural_checks(2)),
		%% Plural for larger counts
		?assertEqual("checks", plural_checks(10)).

	buildEvent_unknown_system_test() ->
		%% System = unknown (atom) should not crash — happens when /_info returns non-200
		FailingCheck = #{<<"fetch-info">> => #{<<"ok">> => false}},
		?assertEqual(
			{"monitoringAlert", "1 failing check on unknown (foo.example.com): fetch-info", FailingCheck, "routine"},
			buildEvent("foo.example.com", unknown, FailingCheck, #{}, false)
		).

	build_failing_checks_array_test() ->
		%% Empty map → empty array
		?assertEqual([], build_failing_checks_array(#{})),
		%% Single check with debug and techDetail
		Single = #{<<"fetch-info">> => #{
			<<"ok">> => false,
			<<"debug">> => <<"Connection refused">>,
			<<"techDetail">> => <<"Fetches /_info">>
		}},
		?assertEqual(
			[#{<<"check">> => <<"fetch-info">>, <<"debug">> => <<"Connection refused">>, <<"techDetail">> => <<"Fetches /_info">>}],
			build_failing_checks_array(Single)
		),
		%% Check with no debug/techDetail keys → fields default to empty binary
		Bare = #{<<"foo">> => #{<<"ok">> => false}},
		?assertEqual(
			[#{<<"check">> => <<"foo">>, <<"debug">> => <<>>, <<"techDetail">> => <<>>}],
			build_failing_checks_array(Bare)
		).

	notify_startup_inets_not_started_test() ->
		%% When LOGANNE_ENDPOINT is set but inets is not running, notify_startup/0 must
		%% return ok without crashing — this is the production failure mode from the
		%% 2026-05-24 incident where notify_startup was called before the fetchers started inets.
		os:putenv("LOGANNE_ENDPOINT", "http://127.0.0.1:1/events"),
		os:putenv("APP_ORIGIN", "https://monitoring.l42.eu"),
		case lists:keyfind(inets, 1, application:which_applications()) of
			false ->
				%% inets not running: exercise the try/catch path directly.
				?assertEqual(ok, notify_startup());
			_ ->
				%% inets already running in this test environment — stopping it would
				%% kill httpc_manager and crash the shared test VM (CI failure mode).
				%% Skip the stop; the try/catch is the defence-in-depth guard, and the
				%% ordering fix in server.erl is the real production fix.
				ok
		end,
		os:unsetenv("LOGANNE_ENDPOINT"),
		os:unsetenv("APP_ORIGIN").

	notify_builds_url_test() ->
		os:putenv("APP_ORIGIN", "https://monitoring.l42.eu"),
		Request = send_to_local_server("202 Accepted", fun() ->
			notify(#{host => "foo.example.com", system => "lucos_foo",
			         failing_checks => #{<<"ci">> => #{<<"ok">> => false}}, was_failing => #{},
			         suppressed => true, metrics => #{}})
		end),
		os:unsetenv("APP_ORIGIN"),
		[_Headers, Body] = string:split(Request, "\r\n\r\n"),
		Event = jiffy:decode(list_to_binary(Body), [return_maps]),
		?assertMatch(#{<<"url">> := <<"https://monitoring.l42.eu/#system-lucos_foo">>,
		               <<"type">> := <<"monitoringAlertSuppressed">>, <<"level">> := <<"detail">>}, Event).

-endif.
