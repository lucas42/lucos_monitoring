-module(fetcher_circleci).
-export([start/1, parseConfigyRepos/2, slotOffsetMs/3, nextSleepMs/2]).

-define(PERIOD_MS, 60000).
-include_lib("eunit/include/eunit.hrl").

% Reads the CI repo lists (written at build time from configy) and spawns a
% recurring CI check process for each repo.
start(StatePid) ->
	{ok, _} = application:ensure_all_started([ssl, inets]),
	{ok, SystemsBody} = file:read_file("./config/all-systems-list.json"),
	{ok, ComponentsBody} = file:read_file("./config/ci-components-list.json"),
	{ok, ScriptsBody} = file:read_file("./config/ci-scripts-list.json"),
	% Each list's entries default to that list's type.
	% DefaultType is the atom used when an entry has no explicit "type" field.
	Repos = parseConfigyRepos(binary_to_list(SystemsBody), system) ++
	        parseConfigyRepos(binary_to_list(ComponentsBody), component) ++
	        parseConfigyRepos(binary_to_list(ScriptsBody), script),
	Count = length(Repos),
	Now = erlang:monotonic_time(millisecond),
	lists:foreach(fun({Index, {RepoId, Type, Host}}) ->
		Deadline = Now + slotOffsetMs(Index, Count, ?PERIOD_MS),
		spawn(fun() -> ciRepoLoop(StatePid, RepoId, Type, Host, Deadline) end)
	end, lists:zip(lists:seq(0, Count - 1), Repos)).

% Start offset (ms) of the Index'th of Count loops, spread evenly across the period.
slotOffsetMs(Index, Count, PeriodMs) ->
	Index * PeriodMs div Count.

% Time to sleep until Deadline; never negative, so an overrunning iteration starts the next immediately.
nextSleepMs(Deadline, Now) ->
	max(0, Deadline - Now).

% Parses a JSON array of repo entries. DefaultType is the atom used when an
% entry has no "type" field. Returns a list of {RepoId, Type, Host} triples.
parseConfigyRepos(Body, DefaultType) ->
	Repos = jiffy:decode(Body, [return_maps]),
	[{binary_to_list(maps:get(<<"id">>, Repo)),
	  binary_to_atom(maps:get(<<"type">>, Repo, atom_to_binary(DefaultType)), utf8),
	  repoHost(Repo)} || Repo <- Repos].

repoHost(Repo) ->
	case maps:get(<<"domain">>, Repo, null) of
		null -> "";
		Domain -> binary_to_list(Domain)
	end.

ciRepoLoop(StatePid, RepoId, Type, Host, Deadline) ->
	timer:sleep(nextSleepMs(Deadline, erlang:monotonic_time(millisecond))),
	try
		Slug = "github/lucas42/" ++ RepoId,
		CIChecks = checkCIForSlug(Slug),
		ok = gen_server:cast(StatePid, {updateSystem, Host, RepoId, Type, circleci, CIChecks, #{}})
	catch
		ExceptionClass:Term:StackTrace ->
			logger:error("ExceptionClass: ~p Term: ~p StackTrace: ~p", [ExceptionClass, Term, StackTrace])
	end,
	ciRepoLoop(StatePid, RepoId, Type, Host, Deadline + ?PERIOD_MS).

% make_third_party_probe_check/2 builds a circleci checks-map in the ok: unknown state
% for use when a transport or API error prevents fetching from CircleCI.
%
% CircleCI is a third-party service: its unreachability says nothing about the probed
% system's CI health — the UnknownsGate (consecutiveUnknownsCount threshold in
% monitoring_state_server) is the correct suppression mechanism.  The gate holds the
% previously-known state until N consecutive unknowns indicate a persistent problem.
%
% DO NOT add failThreshold to checks produced by this helper.  failThreshold gates
% ok: false transitions — the circleci fetcher only emits ok: false for actual
% workflow failures, never for transport errors.  Adding failThreshold would gate the
% wrong state and leave transient CircleCI API blips unaddressed.
% See the FailsGate comment in monitoring_state_server.erl.
make_third_party_probe_check(TechDetail, Debug) ->
	#{<<"circleci">> => #{<<"ok">> => unknown, <<"techDetail">> => TechDetail, <<"debug">> => Debug}}.

% CircleCI pipeline check logic. Returns a checks map:
%   - #{} (empty) when the project has no CI configured (404) — the state
%     server will prune any stale circleci check from its normalised cache.
%   - A circleci check with ok => unknown for transport/API errors — this
%     keeps the existing check state until we hear back reliably.
checkCIForSlug(Slug) ->
	TechDetail = <<"Checks status of recent circleCI pipelines">>,
	Token = os:getenv("CIRCLECI_API_TOKEN", ""),
	AuthHeader = {"Circle-Token", Token},
	UAHeader = {"User-Agent", os:getenv("SYSTEM", "")},
	% Fetch the last 5 pipelines so that a failed pipeline followed by a
	% push-to-fix (which creates a new pipeline) is still detected.
	PipelineUrl = "https://circleci.com/api/v2/project/"++Slug++"/pipeline?branch=main&limit=5",
	case httpc:request(get, {PipelineUrl, [{"Accept","application/json"}, AuthHeader, UAHeader]}, [{timeout, timer:seconds(5)},{ssl,[{verify, verify_peer},{cacerts, public_key:cacerts_get()}]}], []) of
		{ok, {{_Version, 200, _ReasonPhrase}, _Headers, PipelineBody}} ->
			PipelineResponse = jiffy:decode(PipelineBody, [return_maps]),
			handlePipelineItems(Slug, maps:get(<<"items">>, PipelineResponse, []), AuthHeader, UAHeader, TechDetail);
		{ok, {{_Version, 404, _ReasonPhrase}, _Headers, _Body}} ->
			% No CI configured for this repo — return empty so the state server
			% can prune any stale circleci check from its normalised cache.
			#{};
		{ok, {{_Version, StatusCode, ReasonPhrase}, _Headers, _Body}} ->
			make_third_party_probe_check(TechDetail, list_to_binary("Received HTTP response with status "++integer_to_list(StatusCode)++" "++ReasonPhrase++" from pipeline endpoint"));
		{error, Error} ->
			% Transport error — return unknown so existing check state is held
			% until we can reach CircleCI again. This may be a transient network
			% issue rather than a missing CI project.
			logger:warning("CircleCI API request failed for ~p: ~p", [Slug, Error]),
			make_third_party_probe_check(TechDetail, list_to_binary(io_lib:format("Transport error contacting CircleCI API: ~p", [Error])))
	end.

% Processes the list of pipeline items returned by the CircleCI API.
% An empty list means no active CircleCI project — treat as exempt (no check).
% A non-empty list means we fetch workflows and evaluate their status.
handlePipelineItems(Slug, [], _AuthHeader, _UAHeader, _TechDetail) ->
	logger:info("No recent pipelines for ~p — CircleCI project may not be active", [Slug]),
	#{};
handlePipelineItems(Slug, [LatestPipeline | OtherPipelines], AuthHeader, UAHeader, TechDetail) ->
	PipelineNumber = maps:get(<<"number">>, LatestPipeline),
	LatestPipelineUrl = "https://app.circleci.com/pipelines/"++Slug++"/"++integer_to_list(PipelineNumber),
	case fetchWorkflowsForPipeline(LatestPipeline, AuthHeader, UAHeader) of
		{error, Reason} ->
			% If the most recent pipeline's workflow fetch fails, return unknown rather
			% than letting an older pipeline's workflows surface as the current state.
			make_third_party_probe_check(TechDetail, list_to_binary("Workflow fetch failed for most recent pipeline: " ++ Reason));
		{ok, LatestWorkflows} ->
			OlderWorkflows = collectAllWorkflows(OtherPipelines, AuthHeader, UAHeader),
			checkWorkflowStatuses(Slug, LatestWorkflows ++ OlderWorkflows, LatestPipelineUrl, TechDetail)
	end.

% Fetches workflows for a single pipeline. Returns {ok, Items} on success or
% {error, Reason} on any HTTP or transport failure.
fetchWorkflowsForPipeline(Pipeline, AuthHeader, UAHeader) ->
	PipelineId = binary_to_list(maps:get(<<"id">>, Pipeline)),
	WorkflowUrl = "https://circleci.com/api/v2/pipeline/"++PipelineId++"/workflow",
	case httpc:request(get, {WorkflowUrl, [{"Accept","application/json"}, AuthHeader, UAHeader]}, [{timeout, timer:seconds(5)},{ssl,[{verify, verify_peer},{cacerts, public_key:cacerts_get()}]}], []) of
		{ok, {{_Version, 200, _ReasonPhrase}, _Headers, WorkflowBody}} ->
			WorkflowResponse = jiffy:decode(WorkflowBody, [return_maps]),
			{ok, maps:get(<<"items">>, WorkflowResponse, [])};
		{ok, {{_Version, StatusCode, ReasonPhrase}, _Headers, _Body}} ->
			{error, "HTTP "++integer_to_list(StatusCode)++" "++ReasonPhrase};
		{error, Error} ->
			{error, lists:flatten(io_lib:format("~p", [Error]))}
	end.

% Fetches workflows for each pipeline in the list and concatenates them into a
% single flat list. Errors fetching a pipeline's workflows are silently skipped
% so that a transient API failure on one older pipeline doesn't hide results from others.
collectAllWorkflows([], _AuthHeader, _UAHeader) -> [];
collectAllWorkflows([Pipeline | Rest], AuthHeader, UAHeader) ->
	Workflows = case fetchWorkflowsForPipeline(Pipeline, AuthHeader, UAHeader) of
		{ok, Items} -> Items;
		{error, _} -> []
	end,
	Workflows ++ collectAllWorkflows(Rest, AuthHeader, UAHeader).

% For each workflow name, keep only the most recent workflow (by created_at).
% This ensures that a successful retry supersedes an earlier failure with the same name.
keepLatestWorkflowPerName(Workflows) ->
	LatestByName = lists:foldl(fun(W, Acc) ->
		Name = maps:get(<<"name">>, W, <<"">>),
		CreatedAt = maps:get(<<"created_at">>, W, <<"">>),
		case maps:find(Name, Acc) of
			{ok, Existing} ->
				ExistingCreatedAt = maps:get(<<"created_at">>, Existing, <<"">>),
				if CreatedAt > ExistingCreatedAt -> maps:put(Name, W, Acc);
				   true -> Acc
				end;
			error ->
				maps:put(Name, W, Acc)
		end
	end, #{}, Workflows),
	maps:values(LatestByName).

checkWorkflowStatuses(_Slug, [], PipelineUrl, TechDetail) ->
	#{<<"circleci">> => #{
		<<"ok">> => true,
		<<"techDetail">> => TechDetail,
		<<"debug">> => <<"No workflows found for most recent pipeline">>,
		<<"link">> => list_to_binary(PipelineUrl)
	}};
checkWorkflowStatuses(_Slug, Workflows, PipelineUrl, TechDetail) ->
	LatestWorkflows = keepLatestWorkflowPerName(Workflows),
	FailedWorkflows = [W || W <- LatestWorkflows, maps:get(<<"status">>, W, null) =:= <<"failed">>],
	RunningWorkflows = [W || W <- LatestWorkflows, maps:get(<<"status">>, W, null) =:= <<"running">>],
	case FailedWorkflows of
		[FailedWorkflow | _] ->
			WorkflowName = maps:get(<<"name">>, FailedWorkflow, <<"unknown">>),
			WorkflowId = binary_to_list(maps:get(<<"id">>, FailedWorkflow, <<"">>)),
			WorkflowLink = PipelineUrl++"/workflows/"++WorkflowId,
			#{<<"circleci">> => #{
				<<"ok">> => false,
				<<"techDetail">> => TechDetail,
				<<"debug">> => <<"Workflow \"", WorkflowName/binary, "\" failed">>,
				<<"link">> => list_to_binary(WorkflowLink)
			}};
		[] ->
			case RunningWorkflows of
				[_ | _] ->
					#{<<"circleci">> => #{
						<<"ok">> => true,
						<<"techDetail">> => TechDetail,
						<<"debug">> => <<"Pipeline is still running">>,
						<<"link">> => list_to_binary(PipelineUrl)
					}};
				[] ->
					#{<<"circleci">> => #{
						<<"ok">> => true,
						<<"techDetail">> => TechDetail,
						<<"link">> => list_to_binary(PipelineUrl)
					}}
			end
	end.

-ifdef(TEST).
	slotOffsetMs_distinct_and_even_test() ->
		Offsets = [slotOffsetMs(I, 56, 60000) || I <- lists:seq(0, 55)],
		?assertEqual(56, length(lists:usort(Offsets))),
		?assertEqual(0, hd(Offsets)),
		?assert(lists:last(Offsets) < 60000),
		Gaps = lists:zipwith(fun(A, B) -> B - A end, lists:droplast(Offsets), tl(Offsets)),
		?assert(lists:all(fun(G) -> G >= 1071 andalso G =< 1072 end, Gaps)).

	slotOffsetMs_single_repo_test() ->
		?assertEqual(0, slotOffsetMs(0, 1, 60000)).

	nextSleepMs_overrun_is_zero_test() ->
		?assertEqual(0, nextSleepMs(1000, 1000)),
		?assertEqual(0, nextSleepMs(1000, 9000)).

	nextSleepMs_work_time_does_not_change_period_test() ->
		% Iteration starts at D, takes W ms; the next one must still start at D + Period.
		D = 5000, W = 700,
		NextDeadline = D + 60000,
		?assertEqual(60000 - W, nextSleepMs(NextDeadline, D + W)).

	parseConfigyRepos_test() ->
		% System with a domain: host is the domain.
		% Entry with no domain: host is empty string (no URL to check).
		% DefaultType is used when no "type" field is present.
		Body = "[{\"id\":\"lucos_foo\",\"domain\":\"foo.l42.eu\"},{\"id\":\"lucos_bar\",\"domain\":null}]",
		?assertEqual([{"lucos_foo", system, "foo.l42.eu"}, {"lucos_bar", system, ""}], parseConfigyRepos(Body, system)).

	parseConfigyRepos_default_type_component_test() ->
		% DefaultType component: entries from ci-components-list.json use the component atom.
		% Components with no domain get an empty string host.
		Body = "[{\"id\":\"lucos_comp\",\"domain\":null}]",
		?assertEqual([{"lucos_comp", component, ""}], parseConfigyRepos(Body, component)).

	parseConfigyRepos_default_type_script_test() ->
		% Scripts have no domain at all.
		?assertEqual([{"lucos_agent", script, ""}], parseConfigyRepos("[{\"id\":\"lucos_agent\"}]", script)).

	parseConfigyRepos_explicit_type_overrides_default_test() ->
		% When an entry has an explicit "type" field, it overrides DefaultType.
		Body = "[{\"id\":\"lucos_host\",\"domain\":\"host.l42.eu\",\"type\":\"host\"}]",
		?assertEqual([{"lucos_host", host, "host.l42.eu"}], parseConfigyRepos(Body, system)).

	parseConfigyRepos_empty_test() ->
		?assertEqual([], parseConfigyRepos("[]", system)).

	handlePipelineItems_no_pipelines_test() ->
		% 0 pipelines → exempt (no check). Repos with no active CircleCI project
		% should not appear as passing or failing — they should be invisible.
		Result = handlePipelineItems("github/lucas42/lucos_test", [], {}, {}, <<"tech">>),
		?assertEqual(#{}, Result).

	checkWorkflowStatuses_empty_test() ->
		% No workflows → ok with debug note
		Result = checkWorkflowStatuses("github/lucas42/lucos_test", [], "https://app.circleci.com/pipelines/github/lucas42/lucos_test/42", <<"Checks status of most recent circleCI pipeline">>),
		?assertEqual(#{<<"circleci">> => #{
			<<"ok">> => true,
			<<"techDetail">> => <<"Checks status of most recent circleCI pipeline">>,
			<<"debug">> => <<"No workflows found for most recent pipeline">>,
			<<"link">> => <<"https://app.circleci.com/pipelines/github/lucas42/lucos_test/42">>
		}}, Result).

	checkWorkflowStatuses_success_test() ->
		% Single successful workflow → ok
		Workflows = [#{<<"id">> => <<"wf-1">>, <<"name">> => <<"build-deploy">>, <<"status">> => <<"success">>}],
		Result = checkWorkflowStatuses("github/lucas42/lucos_test", Workflows, "https://app.circleci.com/pipelines/github/lucas42/lucos_test/42", <<"Checks status of most recent circleCI pipeline">>),
		?assertEqual(#{<<"circleci">> => #{
			<<"ok">> => true,
			<<"techDetail">> => <<"Checks status of most recent circleCI pipeline">>,
			<<"link">> => <<"https://app.circleci.com/pipelines/github/lucas42/lucos_test/42">>
		}}, Result).

	checkWorkflowStatuses_failed_test() ->
		% Single failed workflow → not ok, links to workflow (pipeline number included in URL)
		Workflows = [#{<<"id">> => <<"wf-2">>, <<"name">> => <<"build-deploy">>, <<"status">> => <<"failed">>}],
		Result = checkWorkflowStatuses("github/lucas42/lucos_test", Workflows, "https://app.circleci.com/pipelines/github/lucas42/lucos_test/42", <<"Checks status of most recent circleCI pipeline">>),
		?assertEqual(#{<<"circleci">> => #{
			<<"ok">> => false,
			<<"techDetail">> => <<"Checks status of most recent circleCI pipeline">>,
			<<"debug">> => <<"Workflow \"build-deploy\" failed">>,
			<<"link">> => <<"https://app.circleci.com/pipelines/github/lucas42/lucos_test/42/workflows/wf-2">>
		}}, Result).

	checkWorkflowStatuses_failed_wins_over_success_test() ->
		% One failed, one success → not ok (failed takes priority, no race condition)
		Workflows = [
			#{<<"id">> => <<"wf-1">>, <<"name">> => <<"build-amd64">>, <<"status">> => <<"failed">>},
			#{<<"id">> => <<"wf-2">>, <<"name">> => <<"test-api">>, <<"status">> => <<"success">>}
		],
		Result = checkWorkflowStatuses("github/lucas42/lucos_test", Workflows, "https://app.circleci.com/pipelines/github/lucas42/lucos_test/42", <<"Checks status of most recent circleCI pipeline">>),
		?assertMatch(#{<<"circleci">> := #{<<"ok">> := false}}, Result).

	checkWorkflowStatuses_running_test() ->
		% All running → ok with debug note
		Workflows = [#{<<"id">> => <<"wf-1">>, <<"name">> => <<"build-deploy">>, <<"status">> => <<"running">>}],
		Result = checkWorkflowStatuses("github/lucas42/lucos_test", Workflows, "https://app.circleci.com/pipelines/github/lucas42/lucos_test/42", <<"Checks status of most recent circleCI pipeline">>),
		?assertEqual(#{<<"circleci">> => #{
			<<"ok">> => true,
			<<"techDetail">> => <<"Checks status of most recent circleCI pipeline">>,
			<<"debug">> => <<"Pipeline is still running">>,
			<<"link">> => <<"https://app.circleci.com/pipelines/github/lucas42/lucos_test/42">>
		}}, Result).

	checkWorkflowStatuses_on_hold_test() ->
		% on_hold (awaiting approval) → treated as ok (no action to take yet)
		Workflows = [#{<<"id">> => <<"wf-1">>, <<"name">> => <<"build-deploy">>, <<"status">> => <<"on_hold">>}],
		Result = checkWorkflowStatuses("github/lucas42/lucos_test", Workflows, "https://app.circleci.com/pipelines/github/lucas42/lucos_test/42", <<"Checks status of most recent circleCI pipeline">>),
		?assertEqual(#{<<"circleci">> => #{
			<<"ok">> => true,
			<<"techDetail">> => <<"Checks status of most recent circleCI pipeline">>,
			<<"link">> => <<"https://app.circleci.com/pipelines/github/lucas42/lucos_test/42">>
		}}, Result).

	checkWorkflowStatuses_retry_success_supersedes_failure_test() ->
		% A successful re-run (same workflow name, later created_at) should supersede an earlier failure.
		% This is the bug described in #34: manual retries were being ignored.
		Workflows = [
			#{<<"id">> => <<"wf-1">>, <<"name">> => <<"build-deploy">>, <<"status">> => <<"failed">>,  <<"created_at">> => <<"2026-02-22T16:42:52.000Z">>},
			#{<<"id">> => <<"wf-2">>, <<"name">> => <<"build-deploy">>, <<"status">> => <<"success">>, <<"created_at">> => <<"2026-02-22T17:52:17.000Z">>}
		],
		Result = checkWorkflowStatuses("github/lucas42/lucos_test", Workflows, "https://app.circleci.com/pipelines/github/lucas42/lucos_test/42", <<"Checks status of most recent circleCI pipeline">>),
		?assertMatch(#{<<"circleci">> := #{<<"ok">> := true}}, Result).

	keepLatestWorkflowPerName_test() ->
		% Single workflow → returned as-is
		W1 = #{<<"id">> => <<"wf-1">>, <<"name">> => <<"build-deploy">>, <<"created_at">> => <<"2026-02-22T16:00:00.000Z">>},
		?assertEqual([W1], keepLatestWorkflowPerName([W1])),

		% Two workflows with the same name → only the later one survives
		W2 = #{<<"id">> => <<"wf-2">>, <<"name">> => <<"build-deploy">>, <<"created_at">> => <<"2026-02-22T17:00:00.000Z">>},
		?assertEqual([W2], keepLatestWorkflowPerName([W1, W2])),

		% Two workflows with different names → both survive
		W3 = #{<<"id">> => <<"wf-3">>, <<"name">> => <<"test-api">>, <<"created_at">> => <<"2026-02-22T16:00:00.000Z">>},
		Result = keepLatestWorkflowPerName([W1, W3]),
		?assertEqual(2, length(Result)),
		?assert(lists:member(W1, Result)),
		?assert(lists:member(W3, Result)).

	% A failed workflow from an older pipeline is superseded by a success in a newer
	% pipeline when workflows from both pipelines are combined into a single list.
	% This is the cross-pipeline case that was previously invisible to monitoring:
	% failed pipeline N, then push-to-fix creates pipeline N+1 (success).
	checkWorkflowStatuses_cross_pipeline_success_supersedes_failure_test() ->
		Workflows = [
			% Older pipeline: failed
			#{<<"id">> => <<"wf-old">>, <<"name">> => <<"build-deploy">>, <<"status">> => <<"failed">>,  <<"created_at">> => <<"2026-03-13T17:11:00.000Z">>},
			% Newer pipeline: success (push-to-fix)
			#{<<"id">> => <<"wf-new">>, <<"name">> => <<"build-deploy">>, <<"status">> => <<"success">>, <<"created_at">> => <<"2026-03-13T17:15:00.000Z">>}
		],
		Result = checkWorkflowStatuses("github/lucas42/lucos_test", Workflows, "https://app.circleci.com/pipelines/github/lucas42/lucos_test/43", <<"Checks status of recent circleCI pipelines">>),
		?assertMatch(#{<<"circleci">> := #{<<"ok">> := true}}, Result).

	% A failed workflow from a newer pipeline is NOT superseded by a success from an
	% older one: the failure is the most recent state and must be surfaced.
	checkWorkflowStatuses_cross_pipeline_failure_after_success_test() ->
		Workflows = [
			% Older pipeline: success
			#{<<"id">> => <<"wf-old">>, <<"name">> => <<"build-deploy">>, <<"status">> => <<"success">>, <<"created_at">> => <<"2026-03-13T17:11:00.000Z">>},
			% Newer pipeline: failed (regression)
			#{<<"id">> => <<"wf-new">>, <<"name">> => <<"build-deploy">>, <<"status">> => <<"failed">>,  <<"created_at">> => <<"2026-03-13T17:22:00.000Z">>}
		],
		Result = checkWorkflowStatuses("github/lucas42/lucos_test", Workflows, "https://app.circleci.com/pipelines/github/lucas42/lucos_test/44", <<"Checks status of recent circleCI pipelines">>),
		?assertMatch(#{<<"circleci">> := #{<<"ok">> := false}}, Result).

	% make_third_party_probe_check: positive — produces a circleci check with ok: unknown
	% and the expected techDetail / debug fields.
	make_third_party_probe_check_shape_test() ->
		TechDetail = <<"Checks status of recent circleCI pipelines">>,
		Debug = <<"Transport error contacting CircleCI API: {failed_connect,[]}">>,
		Result = make_third_party_probe_check(TechDetail, Debug),
		#{<<"circleci">> := Check} = Result,
		?assertEqual(unknown, maps:get(<<"ok">>, Check)),
		?assertEqual(TechDetail, maps:get(<<"techDetail">>, Check)),
		?assertEqual(Debug, maps:get(<<"debug">>, Check)).

	% make_third_party_probe_check: negative — the result must NOT carry failThreshold.
	% Third-party API errors say nothing about the probed system's CI health; the
	% UnknownsGate (consecutive-unknowns threshold in monitoring_state_server) is the
	% correct mechanism.  failThreshold would gate the wrong state.
	make_third_party_probe_check_no_failThreshold_test() ->
		Result = make_third_party_probe_check(<<"tech">>, <<"debug">>),
		#{<<"circleci">> := Check} = Result,
		?assertNot(maps:is_key(<<"failThreshold">>, Check)).

-endif.
