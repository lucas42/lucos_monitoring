-module(stream_handler).
-export([start/0, subscribe/1, make_publish_fun/0]).

% Starts the stream handler process and registers it under the atom 'stream_handler'.
% The handler maintains a list of subscriber PIDs (one per connected SSE client).
start() ->
	Pid = spawn(fun() -> loop([]) end),
	register(stream_handler, Pid),
	Pid.

% Publish hook for monitoring_state_server. Sends data, not HTML: rendering happens in loop/1.
make_publish_fun() ->
	fun(SystemList) -> stream_handler ! {publish, SystemList} end.

% Long enough for one whole update to reach a slow but working client
-define(SEND_TIMEOUT_MS, 60000).
% Defeats nginx proxy_read_timeout (default 60s)
-define(HEARTBEAT_MS, 25000).

% Called from server.erl after sending SSE response headers.
% Registers the calling process as a subscriber, then enters a receive loop
% that writes SSE events to the socket and sends heartbeats.
% This call blocks until the client disconnects or stops reading.
subscribe(Socket) ->
	subscribe(Socket, ?SEND_TIMEOUT_MS, ?HEARTBEAT_MS).

subscribe(Socket, SendTimeout, Heartbeat) ->
	% Without a timeout, a client which stops reading blocks send forever while updates queue up
	inet:setopts(Socket, [{send_timeout, SendTimeout}, {send_timeout_close, true}]),
	stream_handler ! {subscribe, self()},
	subscriber_loop(Socket, Heartbeat).

% Per-client receive loop: waits for {sse_event, Packet} messages from the handler
% or sends a heartbeat comment after a period of inactivity.
subscriber_loop(Socket, Heartbeat) ->
	receive
		{sse_event, Packet} ->
			send_to_client(Socket, Heartbeat, drain_events(Packet))
	after Heartbeat ->
		send_to_client(Socket, Heartbeat, <<": ping\n\n">>)
	end.

send_to_client(Socket, Heartbeat, Packet) ->
	case gen_tcp:send(Socket, Packet) of
		ok ->
			subscriber_loop(Socket, Heartbeat);
		_ ->
			stream_handler ! {unsubscribe, self()},
			gen_tcp:close(Socket)
	end.

% Discards superseded updates already in the mailbox, returning the newest.
drain_events(Latest) ->
	receive
		{sse_event, Newer} -> drain_events(Newer)
	after 0 ->
		Latest
	end.

% The stream handler process loop. Maintains a list of subscriber PIDs.
% On publish, renders only the newest queued system list, and only if a subscriber is alive.
loop(Clients) ->
	receive
		{subscribe, Pid} ->
			loop([Pid | Clients]);
		{unsubscribe, Pid} ->
			loop(lists:delete(Pid, Clients));
		{publish, SystemList} ->
			Latest = drain_publishes(SystemList),
			AliveClients = [Pid || Pid <- Clients, is_process_alive(Pid)],
			case AliveClients of
				[] -> ok;
				_ ->
					% Formatted once as a binary, so that all clients share one copy
					Packet = iolist_to_binary(format_sse_data(view:render_dashboard_block(Latest))),
					lists:foreach(fun(Pid) -> Pid ! {sse_event, Packet} end, AliveClients)
			end,
			loop(AliveClients)
	end.

% Discards superseded publishes already in the mailbox, returning the newest.
drain_publishes(Latest) ->
	receive
		{publish, Newer} -> drain_publishes(Newer)
	after 0 ->
		Latest
	end.

% Formats an HTML fragment as an SSE data event.
% Each line of the HTML becomes a 'data: <line>' SSE field line.
% The event is terminated by a blank line (\n\n).
format_sse_data(Html) ->
	% A bare \r also ends a line in SSE
	Prefixed = re:replace(Html, "\r\n|\r|\n", "\ndata: ", [global, {return, list}]),
	"data: " ++ Prefixed ++ "\n\n".

-ifdef(TEST).
	-include_lib("eunit/include/eunit.hrl").

	format_sse_data_single_line_test() ->
		Result = format_sse_data("<div>hello</div>"),
		?assertEqual("data: <div>hello</div>\n\n", Result).

	format_sse_data_multi_line_test() ->
		Result = format_sse_data("<div>\nhello\n</div>"),
		?assertEqual("data: <div>\ndata: hello\ndata: </div>\n\n", Result).

	format_sse_data_carriage_return_test() ->
		?assertEqual("data: a\ndata: event: b\ndata: c\n\n", format_sse_data("a\revent: b\r\nc")).

	format_sse_data_empty_test() ->
		Result = format_sse_data(""),
		?assertEqual("data: \n\n", Result).

	% Queues every message before the loop starts, so coalescing is deterministic.
	run_loop_with_queued(Messages) ->
		Pid = spawn(fun() -> receive go -> loop([]) end end),
		lists:foreach(fun(Message) -> Pid ! Message end, Messages),
		Pid ! go,
		Pid.

	receive_events() ->
		receive
			{sse_event, Packet} -> [Packet | receive_events()]
		after 200 ->
			[]
		end.

	publish_without_subscriber_does_not_render_test() ->
		% Rendering a non-list would crash the loop
		Pid = run_loop_with_queued([{publish, not_a_system_list}]),
		timer:sleep(50),
		?assert(is_process_alive(Pid)),
		exit(Pid, kill).

	publish_burst_renders_only_latest_test() ->
		Latest = [],
		Pid = run_loop_with_queued([{subscribe, self()}, {publish, not_a_system_list}, {publish, Latest}]),
		Expected = iolist_to_binary(format_sse_data(view:render_dashboard_block(Latest))),
		?assertEqual([Expected], receive_events()),
		exit(Pid, kill).

	publish_after_burst_is_still_sent_test() ->
		Pid = run_loop_with_queued([{subscribe, self()}, {publish, []}]),
		?assertEqual(1, length(receive_events())),
		Pid ! {publish, []},
		?assertEqual(1, length(receive_events())),
		exit(Pid, kill).

	% A connected pair of loopback sockets, with small buffers so that sends block early
	socket_pair() ->
		{ok, Listen} = gen_tcp:listen(0, [binary, {active, false}, {ip, {127,0,0,1}}, {sndbuf, 4096}]),
		{ok, Port} = inet:port(Listen),
		{ok, Client} = gen_tcp:connect({127,0,0,1}, Port, [binary, {active, false}, {recbuf, 4096}]),
		{ok, Server} = gen_tcp:accept(Listen),
		gen_tcp:close(Listen),
		{Server, Client}.

	% Runs a subscriber process, with the test process standing in for the stream handler
	start_subscriber(Server, SendTimeout, Heartbeat) ->
		{Pid, Ref} = spawn_monitor(fun() -> receive go -> subscribe(Server, SendTimeout, Heartbeat) end end),
		ok = gen_tcp:controlling_process(Server, Pid),
		Pid ! go,
		receive {subscribe, Pid} -> ok end,
		{Pid, Ref}.

	with_fake_handler(Test) ->
		register(stream_handler, self()),
		try Test() after unregister(stream_handler) end.

	update(Byte) ->
		binary:copy(<<Byte>>, 140000).

	read_until_closed(Client, Delay, Received) ->
		timer:sleep(Delay),
		case gen_tcp:recv(Client, 0, 1000) of
			{ok, Data} -> read_until_closed(Client, Delay, <<Received/binary, Data/binary>>);
			{error, _} -> Received
		end.

	client_which_never_reads_is_dropped_test() ->
		with_fake_handler(fun() ->
			{Server, Client} = socket_pair(),
			{Pid, Ref} = start_subscriber(Server, 200, 60000),
			[Pid ! {sse_event, update($a)} || _ <- lists:seq(1, 2)],
			timer:sleep(50),
			Pid ! {sse_event, update($b)},
			receive {unsubscribe, Pid} -> ok after 3000 -> ?assert(false) end,
			receive {'DOWN', Ref, process, Pid, normal} -> ok after 3000 -> ?assert(false) end,
			gen_tcp:close(Client)
		end).

	only_newest_queued_update_is_sent_test() ->
		with_fake_handler(fun() ->
			{Server, Client} = socket_pair(),
			{Pid, Ref} = start_subscriber(Server, 5000, 60000),
			erlang:suspend_process(Pid),
			[Pid ! {sse_event, Packet} || Packet <- [<<"one">>, <<"two">>, <<"three">>]],
			erlang:resume_process(Pid),
			?assertEqual({ok, <<"three">>}, gen_tcp:recv(Client, 0, 1000)),
			?assertEqual({error, timeout}, gen_tcp:recv(Client, 0, 200)),
			exit(Pid, kill),
			receive {'DOWN', Ref, _, _, _} -> ok end,
			gen_tcp:close(Client)
		end).

	idle_client_gets_heartbeats_and_later_updates_test() ->
		with_fake_handler(fun() ->
			{Server, Client} = socket_pair(),
			{Pid, Ref} = start_subscriber(Server, 5000, 100),
			?assertEqual({ok, <<": ping\n\n">>}, gen_tcp:recv(Client, 8, 1000)),
			Pid ! {sse_event, <<"data: x\n\n">>},
			timer:sleep(20),
			{ok, Data} = gen_tcp:recv(Client, 0, 1000),
			?assertNotEqual(nomatch, binary:match(Data, <<"data: x\n\n">>)),
			exit(Pid, kill),
			receive {'DOWN', Ref, _, _, _} -> ok end,
			gen_tcp:close(Client)
		end).

	% Uses the real send timeout: reading one update takes over 10 seconds
	slow_client_stays_connected_test_() ->
		{timeout, 60, fun() ->
			with_fake_handler(fun() ->
				{Server, Client} = socket_pair(),
				{Pid, Ref} = start_subscriber(Server, ?SEND_TIMEOUT_MS, 60000),
				Pid ! {sse_event, update($a)},
				Started = erlang:monotonic_time(millisecond),
				Read = fun Read(Remaining) when Remaining =< 0 -> ok;
					Read(Remaining) ->
						timer:sleep(80),
						{ok, Data} = gen_tcp:recv(Client, min(1024, Remaining), 1000),
						Read(Remaining - byte_size(Data))
				end,
				Read(140000),
				?assert(erlang:monotonic_time(millisecond) - Started > 10000),
				?assert(is_process_alive(Pid)),
				Pid ! {sse_event, <<"next">>},
				?assertEqual({ok, <<"next">>}, gen_tcp:recv(Client, 4, 1000)),
				exit(Pid, kill),
				receive {'DOWN', Ref, _, _, _} -> ok end,
				gen_tcp:close(Client)
			end)
		end}.

	healthy_client_is_not_held_up_by_stalled_one_test() ->
		Handler = spawn(fun() -> loop([]) end),
		register(stream_handler, Handler),
		{StalledServer, StalledClient} = socket_pair(),
		{HealthyServer, HealthyClient} = socket_pair(),
		Start = fun(Server) ->
			Pid = spawn(fun() -> receive go -> subscribe(Server, 60000, 60000) end end),
			ok = gen_tcp:controlling_process(Server, Pid),
			Pid ! go,
			Pid
		end,
		Stalled = Start(StalledServer),
		Healthy = Start(HealthyServer),
		timer:sleep(50),
		% Too big for the socket buffers, so this blocks the stalled client in send
		Stalled ! {sse_event, update($a)},
		Expected = iolist_to_binary(format_sse_data(view:render_dashboard_block([]))),
		lists:foreach(fun(_) ->
			Handler ! {publish, []},
			?assertEqual({ok, Expected}, gen_tcp:recv(HealthyClient, byte_size(Expected), 1000))
		end, lists:seq(1, 100)),
		?assert(is_process_alive(Stalled)),
		unregister(stream_handler),
		[exit(Pid, kill) || Pid <- [Stalled, Healthy, Handler]],
		gen_tcp:close(StalledClient),
		gen_tcp:close(HealthyClient).

-endif.
