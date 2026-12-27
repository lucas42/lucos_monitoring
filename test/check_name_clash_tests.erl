% Two sources giving a system's checks the same name hide one of them, so it gets logged.
-module(check_name_clash_tests).
-include_lib("eunit/include/eunit.hrl").
-export([log/2]).

% logger handler callback
log(#{level := warning, msg := {Format, Args}}, #{config := Test}) ->
	Test ! {warning, unicode:characters_to_binary(io_lib:format(Format, Args))};
log(_, _) ->
	ok.

warnings_for(Updates) ->
	{ok, Server} = monitoring_state_server:start_link([], fun(_) -> ok end),
	ok = logger:add_handler(?MODULE, ?MODULE, #{config => self()}),
	lists:foreach(fun({Source, Names}) ->
		Checks = maps:from_list([{Name, #{<<"ok">> => true}} || Name <- Names]),
		gen_server:cast(Server, {updateSystem, "foo.example.com", "lucos_foo", system, Source, Checks, #{}})
	end, Updates),
	_ = gen_server:call(Server, {fetch, all}),
	ok = logger:remove_handler(?MODULE),
	unlink(Server),
	ok = gen_server:stop(Server),
	collect().

collect() ->
	receive {warning, Message} -> [Message | collect()] after 0 -> [] end.

clashing_check_names_are_logged_once_test() ->
	Info = {info, [<<"ingestor">>, <<"db">>]},
	Job = {scheduled_jobs, [<<"ingestor">>]},
	[Warning] = warnings_for([Info, Job, Info, Job, {info, []}, Info]),
	?assertEqual(<<"Check ingestor for lucos_foo is reported by more than one source ([info,scheduled_jobs]), so only one is shown">>, Warning).

distinct_check_names_are_not_logged_test() ->
	?assertEqual([], warnings_for([{info, [<<"db">>]}, {scheduled_jobs, [<<"ingestor">>]}, {info, [<<"db">>]}])).
