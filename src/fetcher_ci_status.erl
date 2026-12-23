-module(fetcher_ci_status).
% Reads the `ci/circleci:*` commit statuses on each repo's default branch HEAD,
% with a few batched GitHub GraphQL queries per period.
-export([start/1]).
% The state server re-renders the dashboard for every update, and can't answer
% requests until it's done, so updates are spread out to let requests in between.
% Must come before including eunit.hrl, which itself defines TEST in every build.
-ifdef(TEST).
-define(UPDATE_GAP_MS, 0).
-else.
-define(UPDATE_GAP_MS, 500).
-endif.
-include_lib("eunit/include/eunit.hrl").
	-include("monitoring_state.hrl").

-define(PERIOD_MS, 60000).
% One query for every repo takes over half of GitHub's 10 second limit, and can 502.
-define(BATCH_SIZE, 20).
-define(TECH_DETAIL, <<"Checks the CircleCI commit statuses on the main branch, read from GitHub">>).
-define(SOURCE_TECH_DETAIL, <<"Checks CI statuses can be read from GitHub">>).
-define(CONTEXT_PREFIX, "ci/circleci:").
-define(PUSH_GRACE_SECONDS, 30 * 60).
-define(STUCK_SECONDS, 6 * 60 * 60).
-define(TOKEN_REFRESH_MARGIN_SECONDS, 5 * 60).
% Which of lucos_monitoring's own entries the source check is reported on.
-define(SELF_ID, "lucos_monitoring").

% Reads the CI repo lists (written at build time from configy) and starts the polling loop.
start(StatePid) ->
	{ok, _} = application:ensure_all_started([ssl, inets]),
	Repos = lists:append([readRepos(File, Type) || {File, Type} <- [
		{"./config/all-systems-list.json", system},
		{"./config/ci-components-list.json", component},
		{"./config/ci-scripts-list.json", script}
	]]),
	spawn(fun() -> loop(StatePid, Repos, {none, []}, erlang:monotonic_time(millisecond)) end).

% DefaultType is used when an entry has no explicit "type" field.
readRepos(File, DefaultType) ->
	{ok, Body} = file:read_file(File),
	parseConfigyRepos(Body, DefaultType).

parseConfigyRepos(Body, DefaultType) ->
	[{binary_to_list(maps:get(<<"id">>, Repo)),
	  binary_to_atom(maps:get(<<"type">>, Repo, atom_to_binary(DefaultType)), utf8),
	  repoHost(Repo)} || Repo <- jiffy:decode(Body, [return_maps])].

repoHost(Repo) ->
	case maps:get(<<"domain">>, Repo, null) of
		null -> "";
		Domain -> binary_to_list(Domain)
	end.

% Cache is {Token, Published}: the token to reuse, and the casts last sent for each repo.
loop(StatePid, Repos, {_, Published} = Cache, Deadline) ->
	timer:sleep(max(0, Deadline - erlang:monotonic_time(millisecond))),
	NextCache = try
		poll(StatePid, Repos, Cache)
	catch
		ExceptionClass:Term:StackTrace ->
			logger:error("ExceptionClass: ~p Term: ~p StackTrace: ~p", [ExceptionClass, Term, StackTrace]),
			publishFailure(StatePid, Repos, "Unexpected error processing CI statuses; see logs", Published),
			{none, Published}
	end,
	% If a poll overran, don't fire a burst to catch up.
	loop(StatePid, Repos, NextCache, max(Deadline + ?PERIOD_MS, erlang:monotonic_time(millisecond))).

% One iteration. Returns the Cache for the next one.
poll(StatePid, Repos, {Token, Published}) ->
	case github_app:credentialsConfigured() of
		false ->
			publishSource(StatePid, Repos, sourceCheck(unknown, <<"GitHub App credentials not configured">>)),
			{none, Published};
		true ->
			case currentToken(Token, erlang:system_time(second)) of
				{error, Reason} ->
					publishFailure(StatePid, Repos, Reason, Published),
					{none, Published};
				{ok, Auth, _} = Fresh ->
					case queryBatches(Repos, Auth) of
						{ok, Results} ->
							NewPublished = publishResults(StatePid, Repos, Results),
							publishSource(StatePid, Repos, sourceCheck(true, none)),
							{Fresh, NewPublished};
						{error, Reason} ->
							publishFailure(StatePid, Repos, Reason, Published),
							% Mint a new one next time, in case this one was the problem.
							{none, Published}
					end
			end
	end.

currentToken({ok, _, ExpiresAt} = Token, Now) when ExpiresAt - Now > ?TOKEN_REFRESH_MARGIN_SECONDS ->
	Token;
currentToken(_, _) ->
	github_app:mintToken().

% All or nothing: any failed batch is a failure of the source.
queryBatches([], _Auth) ->
	{ok, []};
queryBatches(Repos, Auth) ->
	{Batch, Rest} = lists:split(min(?BATCH_SIZE, length(Repos)), Repos),
	case query(Batch, Auth) of
		{ok, Results} ->
			case queryBatches(Rest, Auth) of
				{ok, RestResults} -> {ok, Results ++ RestResults};
				Error -> Error
			end;
		Error -> Error
	end.

query(Repos, Auth) ->
	Body = jiffy:encode(#{<<"query">> => buildQuery([Id || {Id, _, _} <- Repos])}),
	case github_app:request(post, "https://api.github.com/graphql", Auth, Body) of
		{ok, 200, ResponseBody} -> parseResponse(jiffy:decode(ResponseBody, [return_maps]), length(Repos));
		{ok, Status, _} -> {error, "GitHub GraphQL returned HTTP " ++ integer_to_list(Status)};
		{error, Reason} -> {error, Reason}
	end.

repoAlias(Index) ->
	<<"r", (integer_to_binary(Index))/binary>>.

% Generated aliases, because repo names like .github aren't valid GraphQL identifiers.
buildQuery(Ids) ->
	Fields = [[repoAlias(Index), ": repository(owner: \"lucas42\", name: ", jiffy:encode(list_to_binary(Id)), ") { ...ci }\n"]
		|| {Index, Id} <- lists:enumerate(0, Ids)],
	iolist_to_binary(["query {\n", Fields, "rateLimit { cost remaining }\n}\n",
		"fragment ci on Repository {\n",
		"  isPrivate\n",
		"  ci: object(expression: \"HEAD:.circleci/config.yml\") { id }\n",
		"  defaultBranchRef { target { ... on Commit {\n",
		"    oid committedDate\n",
		"    status { contexts { context state targetUrl createdAt } }\n",
		"    history(first: 5) { nodes { status { contexts { context } } } }\n",
		"  } } }\n",
		"}\n"]).

% Returns {ok, [RepoData | repo_error]} in the order queried, or {error, Reason} if
% the query as a whole failed.
parseResponse(#{<<"data">> := Data} = Response, Count) when is_map(Data) ->
	logger:debug("GitHub GraphQL rate limit: ~p", [maps:get(<<"rateLimit">>, Data, null)]),
	Errored = [Alias || #{<<"path">> := [Alias | _]} <- maps:get(<<"errors">>, Response, [])],
	Results = [case {lists:member(repoAlias(Index), Errored), maps:get(repoAlias(Index), Data, null)} of
		{false, Repo} when is_map(Repo) -> Repo;
		% The App has no contents permission, so private repos refuse to give their branch.
		{true, #{<<"isPrivate">> := true} = Repo} -> Repo;
		_ -> repo_error
	end || Index <- lists:seq(0, Count - 1)],
	case lists:all(fun(Result) -> Result =:= repo_error end, Results) of
		true -> {error, errorMessage(Response)};
		false -> {ok, Results}
	end;
parseResponse(Response, _Count) ->
	{error, errorMessage(Response)}.

errorMessage(#{<<"errors">> := [#{<<"message">> := Message} | _]}) ->
	"GitHub GraphQL error: " ++ unicode:characters_to_list(Message);
errorMessage(_) ->
	"GitHub GraphQL response contained no data".

% Maps one repo's data to its checks.
repoChecks(RepoId, repo_error, _Now) ->
	check(unknown, <<"GitHub returned an error for this repository">>, commitsLink(RepoId));
repoChecks(_RepoId, #{<<"ci">> := null}, _Now) ->
	#{};
% Can't be read with the App's permissions, so exempt.
repoChecks(_RepoId, #{<<"isPrivate">> := true, <<"defaultBranchRef">> := null}, _Now) ->
	#{};
repoChecks(RepoId, #{<<"defaultBranchRef">> := #{<<"target">> := Commit}}, Now) ->
	case circleContexts(Commit) of
		[] -> noContextChecks(RepoId, Commit, Now);
		Contexts -> contextChecks(Contexts, Now)
	end;
repoChecks(RepoId, _, _Now) ->
	check(unknown, <<"Repository has no default branch">>, commitsLink(RepoId)).

circleContexts(#{<<"status">> := #{<<"contexts">> := Contexts}}) ->
	[C || #{<<"context">> := <<?CONTEXT_PREFIX, _/binary>>} = C <- Contexts];
circleContexts(_) ->
	[].

noContextChecks(RepoId, #{<<"committedDate">> := CommittedDate, <<"history">> := #{<<"nodes">> := History}}, Now) ->
	case lists:any(fun(Commit) -> circleContexts(Commit) =/= [] end, History) of
		% CircleCI doesn't build this repo, despite it having a config file.
		false -> #{};
		true ->
			case Now - timestamp(CommittedDate) < ?PUSH_GRACE_SECONDS of
				true -> check(true, <<"Awaiting CI for new commit">>, commitsLink(RepoId));
				false -> check(unknown, <<"No CircleCI status on the latest commit, though earlier commits had one">>, commitsLink(RepoId))
			end
	end.

contextChecks([First | _] = Contexts, Now) ->
	Failed = [C || #{<<"state">> := State} = C <- Contexts, State =:= <<"FAILURE">> orelse State =:= <<"ERROR">>],
	Pending = [C || #{<<"state">> := State} = C <- Contexts, State =:= <<"PENDING">> orelse State =:= <<"EXPECTED">>],
	case {Failed, Pending} of
		{[#{<<"context">> := Name, <<"targetUrl">> := Url} | _], _} ->
			check(false, <<"\"", Name/binary, "\" failed">>, Url);
		{[], [_ | _]} ->
			#{<<"context">> := Name, <<"createdAt">> := CreatedAt, <<"targetUrl">> := Url} = oldest(Pending),
			case Now - timestamp(CreatedAt) < ?STUCK_SECONDS of
				true -> check(true, <<"Pipeline is still running">>, Url);
				false -> check(unknown, <<"\"", Name/binary, "\" has been pending for over 6 hours">>, Url)
			end;
		{[], []} ->
			check(true, none, maps:get(<<"targetUrl">>, First))
	end.

% RFC 3339 timestamps in the same zone and format sort lexically.
oldest(Contexts) ->
	hd(lists:sort(fun(#{<<"createdAt">> := A}, #{<<"createdAt">> := B}) -> A =< B end, Contexts)).

timestamp(Binary) ->
	calendar:rfc3339_to_system_time(binary_to_list(Binary)).

commitsLink(RepoId) ->
	list_to_binary("https://github.com/lucas42/" ++ RepoId ++ "/commits").

check(Ok, Debug, Link) ->
	Check = #{<<"ok">> => Ok, <<"techDetail">> => ?TECH_DETAIL},
	#{<<"circleci">> => withOptional(<<"link">>, Link, withOptional(<<"debug">>, Debug, Check))}.

withOptional(_Key, Value, Map) when Value =:= none; Value =:= null ->
	Map;
withOptional(Key, Value, Map) ->
	Map#{Key => Value}.

% Returns the casts sent, for holding if the source later fails.
publishResults(StatePid, Repos, Results) ->
	Now = erlang:system_time(second),
	[begin
		Cast = {updateSystem, Host, RepoId, Type, circleci, repoChecks(RepoId, Result, Now), #{}},
		ok = castAndPause(StatePid, Cast),
		Cast
	end || {{RepoId, Type, Host}, Result} <- lists:zip(Repos, Results)].

% The whole source is down: report it once, and leave each repo's last state in place.
% That state is re-sent, as a system which has just been unsuppressed makes no alert
% decision until every one of its sources has reported.
publishFailure(StatePid, Repos, Reason, Published) ->
	logger:warning("Unable to read CI statuses: ~ts", [Reason]),
	lists:foreach(fun({updateSystem, Host, RepoId, Type, circleci, Checks, Metrics}) ->
		Held = maps:map(fun(_, Check) -> Check#{<<"held">> => true} end, Checks),
		ok = castAndPause(StatePid, {updateSystem, Host, RepoId, Type, circleci, Held, Metrics})
	end, Published),
	publishSource(StatePid, Repos, sourceCheck(false, unicode:characters_to_binary(Reason))).

castAndPause(StatePid, Cast) ->
	ok = gen_server:cast(StatePid, Cast),
	timer:sleep(?UPDATE_GAP_MS).

% failThreshold absorbs a transient blip in reaching GitHub.
sourceCheck(Ok, Debug) ->
	Check = #{<<"ok">> => Ok, <<"techDetail">> => ?SOURCE_TECH_DETAIL, <<"failThreshold">> => 3},
	#{<<"ci-status-source">> => withOptional(<<"debug">>, Debug, Check)}.

publishSource(StatePid, Repos, Checks) ->
	{_, Type, Host} = lists:keyfind(?SELF_ID, 1, Repos),
	ok = gen_server:cast(StatePid, {updateSystem, Host, ?SELF_ID, Type, ci_status, Checks, #{}}).

-ifdef(TEST).
	-define(NOW, 1790000000).

	ago(Seconds) ->
		list_to_binary(calendar:system_time_to_rfc3339(?NOW - Seconds, [{offset, "Z"}])).

	context(Name, State, Age) ->
		#{<<"context">> => Name, <<"state">> => State, <<"createdAt">> => ago(Age), <<"targetUrl">> => <<"https://ci/", Name/binary>>}.

	circle(State) ->
		context(<<"ci/circleci: test">>, State, 60).

	status([]) -> null;
	status(Contexts) -> #{<<"contexts">> => Contexts}.

	% A repo whose HEAD has HeadContexts, and whose older commit has OlderContexts.
	repo(HeadContexts, CommitAge, OlderContexts) ->
		Head = #{<<"status">> => status(HeadContexts)},
		#{<<"ci">> => #{<<"id">> => <<"blob">>}, <<"defaultBranchRef">> => #{<<"target">> => Head#{
			<<"committedDate">> => ago(CommitAge),
			<<"history">> => #{<<"nodes">> => [Head, #{<<"status">> => status(OlderContexts)}]}
		}}}.

	result(Repo) ->
		maps:get(<<"circleci">>, repoChecks("lucos_test", Repo, ?NOW)).

	no_config_is_exempt_test() ->
		?assertEqual(#{}, repoChecks("lucos_test", (repo([], 60, []))#{<<"ci">> := null}, ?NOW)).

	success_test() ->
		Check = result(repo([circle(<<"SUCCESS">>)], 60, [])),
		?assertMatch(#{<<"ok">> := true, <<"link">> := <<"https://ci/ci/circleci: test">>}, Check),
		?assertNot(maps:is_key(<<"debug">>, Check)),
		?assertNot(maps:is_key(<<"failThreshold">>, Check)).

	failure_and_error_test() ->
		lists:foreach(fun(State) ->
			Contexts = [circle(<<"PENDING">>), context(<<"ci/circleci: build">>, State, 60)],
			?assertMatch(#{<<"ok">> := false, <<"link">> := <<"https://ci/ci/circleci: build">>, <<"debug">> := <<"\"ci/circleci: build\" failed">>},
				result(repo(Contexts, 60, [])))
		end, [<<"FAILURE">>, <<"ERROR">>]).

	other_contexts_are_ignored_test() ->
		Contexts = [circle(<<"SUCCESS">>), context(<<"something-else">>, <<"FAILURE">>, 60)],
		?assertMatch(#{<<"ok">> := true}, result(repo(Contexts, 60, []))).

	pending_test() ->
		?assertMatch(#{<<"ok">> := true, <<"debug">> := <<"Pipeline is still running">>},
			result(repo([circle(<<"PENDING">>)], 60, []))).

	stuck_pending_test() ->
		Contexts = [circle(<<"PENDING">>), context(<<"ci/circleci: deploy">>, <<"PENDING">>, ?STUCK_SECONDS)],
		?assertMatch(#{<<"ok">> := unknown, <<"debug">> := <<"\"ci/circleci: deploy\" has been pending for over 6 hours">>},
			result(repo(Contexts, ?STUCK_SECONDS, []))).

	new_commit_grace_test() ->
		?assertMatch(#{<<"ok">> := true, <<"debug">> := <<"Awaiting CI for new commit">>},
			result(repo([], 60, [circle(<<"SUCCESS">>)]))).

	never_built_is_exempt_test() ->
		Other = [context(<<"something-else">>, <<"SUCCESS">>, 60)],
		?assertEqual(#{}, repoChecks("lucos_test", repo([], ?PUSH_GRACE_SECONDS, Other), ?NOW)),
		?assertEqual(#{}, repoChecks("lucos_test", repo([], 60, []), ?NOW)).

	stopped_reporting_is_unknown_test() ->
		?assertMatch(#{<<"ok">> := unknown},
			result(repo([], ?PUSH_GRACE_SECONDS, [circle(<<"SUCCESS">>)]))).

	repo_error_and_no_branch_are_unknown_test() ->
		?assertMatch(#{<<"ok">> := unknown}, result(repo_error)),
		?assertMatch(#{<<"ok">> := unknown}, result((repo([], 60, []))#{<<"defaultBranchRef">> := null})).

	partial_errors_test() ->
		Response = #{<<"data">> => #{<<"r0">> => #{<<"ci">> => null}, <<"r1">> => null, <<"r2">> => #{<<"ci">> => null}},
			<<"errors">> => [#{<<"path">> => [<<"r2">>, <<"ci">>], <<"message">> => <<"boom">>}]},
		?assertEqual({ok, [#{<<"ci">> => null}, repo_error, repo_error]}, parseResponse(Response, 3)).

	private_repo_is_exempt_test() ->
		Private = #{<<"isPrivate">> => true, <<"ci">> => null, <<"defaultBranchRef">> => null},
		Response = #{<<"data">> => #{<<"r0">> => Private},
			<<"errors">> => [#{<<"path">> => [<<"r0">>, <<"defaultBranchRef">>], <<"message">> => <<"Resource not accessible by integration">>}]},
		?assertEqual({ok, [Private]}, parseResponse(Response, 1)),
		?assertEqual(#{}, repoChecks(".dotfiles", Private, ?NOW)).

	whole_query_errors_test() ->
		RateLimited = #{<<"errors">> => [#{<<"message">> => <<"API rate limit exceeded">>}]},
		?assertEqual({error, "GitHub GraphQL error: API rate limit exceeded"}, parseResponse(RateLimited, 2)),
		?assertMatch({error, _}, parseResponse(#{<<"data">> => #{<<"r0">> => null}}, 1)),
		?assertMatch({error, _}, parseResponse(#{<<"data">> => null}, 1)).

	build_query_aliases_by_index_test() ->
		Query = buildQuery([".github", "vue-leaflet-antimeridian"]),
		?assertNotEqual(nomatch, binary:match(Query, <<"r0: repository(owner: \"lucas42\", name: \".github\")">>)),
		?assertNotEqual(nomatch, binary:match(Query, <<"r1: repository(owner: \"lucas42\", name: \"vue-leaflet-antimeridian\")">>)).

	casts() ->
		receive {'$gen_cast', Message} -> [Message | casts()]
		after 0 -> []
		end.

	test_repos() ->
		[{"lucos_monitoring", system, "monitoring.l42.eu"}, {"lucos_foo", component, ""}].

	source_down_before_any_success_sends_no_repo_updates_test() ->
		casts(),
		publishFailure(self(), test_repos(), "GitHub GraphQL returned HTTP 401", []),
		?assertMatch([{updateSystem, "monitoring.l42.eu", "lucos_monitoring", system, ci_status,
			#{<<"ci-status-source">> := #{<<"ok">> := false, <<"debug">> := <<"GitHub GraphQL returned HTTP 401">>}}, _}], casts()).

	credentials_absent_is_unknown_test() ->
		os:unsetenv("GITHUB_APP_ID"),
		os:unsetenv("GITHUB_APP_PEM"),
		casts(),
		?assertEqual({none, []}, poll(self(), test_repos(), {none, []})),
		?assertMatch([{updateSystem, _, "lucos_monitoring", system, ci_status,
			#{<<"ci-status-source">> := #{<<"ok">> := unknown, <<"debug">> := <<"GitHub App credentials not configured">>}}, _}], casts()).

	% Passes everything the fetcher has cast to the state server.
	apply_casts(State) ->
		lists:foldl(fun(Cast, Acc) ->
			{noreply, Next} = monitoring_state_server:handle_cast(Cast, Acc),
			Next
		end, State, casts()).

	info_update(State, Ok) ->
		Checks = #{<<"fetch-info">> => #{<<"ok">> => Ok}},
		{noreply, Next} = monitoring_state_server:handle_cast({updateSystem, "", "lucos_foo", component, info, Checks, #{}}, State),
		Next.

	% A state server which has had a healthy info and a CI result for lucos_foo.
	seeded_state(Result) ->
		casts(),
		Self = self(),
		Notifier = fun(Notification) -> Self ! {notified, Notification} end,
		Published = publishResults(self(), [{"lucos_foo", component, ""}], [Result]),
		{info_update(apply_casts({#{}, #{}, [Notifier], #{}, fun(_) -> ok end}), true), Published}.

	% Whether an alert was sent for lucos_foo (as opposed to ci-status-source).
	alerted() ->
		receive
			{notified, #{system := "lucos_foo"}} -> true;
			{notified, _} -> alerted()
		after 0 -> false
		end.

	unsuppressed_system_still_alerts_while_source_down_test() ->
		{State, Published} = seeded_state((repo([], 60, []))#{<<"ci">> := null}),
		{reply, ok, Suppressed} = monitoring_state_server:handle_call({suppress, "lucos_foo"}, from, State),
		{reply, ok, Unsuppressed} = monitoring_state_server:handle_call({unsuppress, "lucos_foo"}, from, Suppressed),
		publishFailure(self(), test_repos(), "down", Published),
		info_update(apply_casts(Unsuppressed), false),
		?assert(alerted()).

	held_unknown_does_not_escalate_test() ->
		{State, Published} = seeded_state(repo_error),
		Final = lists:foldl(fun(_, Acc) ->
			publishFailure(self(), test_repos(), "down", Published),
			apply_casts(Acc)
		end, State, lists:seq(1, 10)),
		{SystemMap, _, _, _, _} = Final,
		#system_state{normalised_cache = Cache} = maps:get("lucos_foo", SystemMap),
		?assertMatch(#{<<"ok">> := unknown, <<"consecutiveUnknownsCount">> := 1}, maps:get(<<"circleci">>, Cache)),
		?assertNot(alerted()).

	token_is_reused_until_close_to_expiry_test() ->
		Token = {ok, fun() -> <<"t">> end, ?NOW + 3600},
		?assertEqual(Token, currentToken(Token, ?NOW)).

	parse_configy_repos_test() ->
		Body = <<"[{\"id\":\"lucos_foo\",\"domain\":\"foo.l42.eu\"},{\"id\":\"lucos_bar\",\"domain\":null},{\"id\":\"lucos_host\",\"type\":\"host\"}]">>,
		?assertEqual([{"lucos_foo", script, "foo.l42.eu"}, {"lucos_bar", script, ""}, {"lucos_host", host, ""}],
			parseConfigyRepos(Body, script)).
-endif.
