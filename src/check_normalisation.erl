-module(check_normalisation).
-export([mergeSourceChecks/1, normaliseChecks/3, failingChecks/1]).

% Alert-suppression chain: UnknownsGate → FailsGate.
%
% Both gates count readings, not updates: a check which isn't in the current source update
% keeps its previous result and counts (see normaliseChecks/3).
%
% UnknownsGate (replaceUnknown/3): tracks consecutiveUnknownsCount.  When a check
%   reports ok: unknown for ≥?CONSECUTIVE_UNKNOWNS_THRESHOLD consecutive polls it
%   flips to ok: false so the FailsGate can evaluate it.  Used by fetchers that probe
%   a third-party service (e.g. CircleCI) — third-party unreachability says nothing
%   about the monitored system's health, so "I couldn't tell" is the right signal.
%
% FailsGate (applyFailThreshold/2): tracks consecutiveFailsCount.  When ok: false
%   is seen for ≥failThreshold consecutive polls (default 1) the failure is surfaced.
%   Used by fetchers that directly probe the system itself (fetch-info, tls-certificate)
%   which stamp failThreshold: 2 to absorb single-poll transient blips.
%
% The two gates chain: an unknown that persists long enough becomes a false (UnknownsGate),
% which the FailsGate then surfaces straight away, whatever its failThreshold.  A direct false
% (e.g. a workflow failure from circleci) skips the UnknownsGate entirely and is only
% subject to the FailsGate.
-define(CONSECUTIVE_UNKNOWNS_THRESHOLD, 5).

% Merges checks from all sources into a single flat map.
% The current sources (info, circleci) write disjoint check key sets,
% so fold ordering doesn't matter in practice. If a future source shares
% keys with an existing one, override order will be non-deterministic
% (map fold order over atom keys is unspecified in Erlang) — revisit then.
mergeSourceChecks(SourceChecksMap) ->
	maps:fold(fun(_, Checks, Acc) ->
		maps:merge(Acc, Checks)
	end, #{}, SourceChecksMap).

% If there's a problem with the 'fetch-info' check, merge the old and new checks to avoid flapiness
mergeMissingInfoChecks(OldChecks, NewChecks) ->
	case maps:get(<<"ok">>, maps:get(<<"fetch-info">>, NewChecks, #{<<"ok">> => unknown}), unknown) of
		true ->
			NewChecks;
		_ ->
			maps:merge(OldChecks, NewChecks)
	end.

% ── UnknownsGate ──────────────────────────────────────────────────────────────
% Replaces ok: unknown with the previously-known value until
% ?CONSECUTIVE_UNKNOWNS_THRESHOLD consecutive unknowns are seen, at which point ok
% is flipped to false so the FailsGate (below) can evaluate it.
replaceUnknown(Key, OldCheck, Check) ->
	case maps:get(<<"ok">>, Check, unknown) of
		unknown ->
			Count = maps:get(<<"consecutiveUnknownsCount">>, OldCheck, 0) + 1,
			Ok = case Count >= ?CONSECUTIVE_UNKNOWNS_THRESHOLD of
				true ->
					false;
				false ->
					logger:notice("Not sending alert for ~p as there has only been ~p recurring failures so far.", [Key, Count]),
					maps:get(<<"ok">>, OldCheck, unknown)
			end,
			Check#{<<"ok">> => Ok, <<"consecutiveUnknownsCount">> => Count};
		_ ->
			Check#{<<"consecutiveUnknownsCount">> => 0}
	end.

% ── FailsGate ─────────────────────────────────────────────────────────────────
% Holds the previous ok state until N consecutive ok: false values are seen.
% failThreshold defaults to 1 (alert on first failure); direct-probe fetchers
% (fetch-info, tls-certificate) stamp failThreshold: 2 to absorb single-poll
% transient blips during deploys or container restarts.
% consecutiveFailsCount resets to 0 on recovery.
applyFailThreshold(OldCheck, #{<<"ok">> := false, <<"consecutiveUnknownsCount">> := UnknownsCount} = Check) ->
	Count = maps:get(<<"consecutiveFailsCount">>, OldCheck, 0) + 1,
	% Enough unknowns in a row have already waited in the UnknownsGate.
	Surface = Count >= maps:get(<<"failThreshold">>, Check, 1) orelse UnknownsCount >= ?CONSECUTIVE_UNKNOWNS_THRESHOLD,
	Ok = case Surface of
		true -> false;
		false -> maps:get(<<"ok">>, OldCheck, unknown)
	end,
	Check#{<<"ok">> => Ok, <<"consecutiveFailsCount">> => Count};
applyFailThreshold(_OldCheck, Check) ->
	% Healthy or unknown — reset the failure counter
	Check#{<<"consecutiveFailsCount">> => 0}.

% Reduces monitoring flapiness by running both alert-suppression gates in sequence.
% ReadChecks holds the checks which were actually read in the current source update.
% Any other check is carried forward from another source, so its previous result stands.
normaliseChecks(OldChecks, NewChecks, ReadChecks) ->
	maps:map(fun(Key, NewCheck) ->
		case OldChecks of
			#{Key := OldCheck} when not is_map_key(Key, ReadChecks) ->
				OldCheck;
			_ ->
				OldCheck = maps:get(Key, OldChecks, #{}),
				applyFailThreshold(OldCheck, replaceUnknown(Key, OldCheck, NewCheck))
		end
	end, mergeMissingInfoChecks(OldChecks, NewChecks)).

failingChecks(Checks) ->
	maps:filter(fun(_, Check) ->
		maps:get(<<"ok">>, Check, unknown) == false
	end, Checks).

-ifdef(TEST).
	-include_lib("eunit/include/eunit.hrl").

	nomaliseChecks_test() ->
		BothRead = #{<<"ci">> => #{}, <<"fetch-info">> => #{}},
		FetchInfoRead = #{<<"fetch-info">> => #{}},
		% Single unknown check: ci goes from ok to unknown (count 0→1, ok held as true)
		?assertEqual(#{<<"ci">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 1, <<"consecutiveFailsCount">> => 0}, <<"fetch-info">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 0}}, normaliseChecks(#{<<"ci">> => #{<<"ok">> => true}}, #{<<"ci">> => #{<<"ok">> => unknown}, <<"fetch-info">> => #{<<"ok">> => true}}, BothRead)),
		% Second consecutive unknown for ci (count 1→2, ok still held as true)
		?assertEqual(#{<<"ci">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 2, <<"consecutiveFailsCount">> => 0}, <<"fetch-info">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 0}}, normaliseChecks(#{<<"ci">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 1}, <<"fetch-info">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 2}}, #{<<"ci">> => #{<<"ok">> => unknown}, <<"fetch-info">> => #{<<"ok">> => true}}, BothRead)),
		% Third consecutive unknown for ci (count 2→3, ok still held as true — below the threshold of 5)
		?assertEqual(#{<<"ci">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 3, <<"consecutiveFailsCount">> => 0}, <<"fetch-info">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 0}}, normaliseChecks(#{<<"ci">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 2}}, #{<<"ci">> => #{<<"ok">> => unknown}, <<"fetch-info">> => #{<<"ok">> => true}}, BothRead)),
		% Fourth consecutive unknown for ci (count 3→4, ok still held as true — one below the threshold)
		?assertEqual(#{<<"ci">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 4, <<"consecutiveFailsCount">> => 0}, <<"fetch-info">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 0}}, normaliseChecks(#{<<"ci">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 3}}, #{<<"ci">> => #{<<"ok">> => unknown}, <<"fetch-info">> => #{<<"ok">> => true}}, BothRead)),
		% Fifth consecutive unknown for ci (count 4→5, hits ?CONSECUTIVE_UNKNOWNS_THRESHOLD, ok flips to false and alerts)
		?assertEqual(#{<<"ci">> => #{<<"ok">> => false, <<"consecutiveUnknownsCount">> => 5, <<"consecutiveFailsCount">> => 1}, <<"fetch-info">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 0}}, normaliseChecks(#{<<"ci">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 4}}, #{<<"ci">> => #{<<"ok">> => unknown}, <<"fetch-info">> => #{<<"ok">> => true}}, BothRead)),
		% fetch-info goes unknown while other checks are carried forward from old state
		?assertEqual(#{<<"item-count">> => #{<<"ok">> => false, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 1}, <<"api-check">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 0}, <<"fetch-info">> => #{<<"ok">> => true,  <<"consecutiveUnknownsCount">> => 1, <<"consecutiveFailsCount">> => 0}}, normaliseChecks(#{<<"item-count">> => #{<<"ok">> => false, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 1}, <<"api-check">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 0}, <<"fetch-info">> => #{<<"ok">> => true}}, #{<<"fetch-info">> => #{<<"ok">> => unknown}}, FetchInfoRead)).

	mergeSourceChecks_test() ->
		% Two disjoint sources produce a flat merged map
		SourceChecksMap = #{
			info => #{<<"fetch-info">> => #{<<"ok">> => true}, <<"tls-certificate">> => #{<<"ok">> => true}},
			circleci => #{<<"circleci">> => #{<<"ok">> => false}}
		},
		Result = mergeSourceChecks(SourceChecksMap),
		?assertEqual(#{
			<<"fetch-info">> => #{<<"ok">> => true},
			<<"tls-certificate">> => #{<<"ok">> => true},
			<<"circleci">> => #{<<"ok">> => false}
		}, Result).

	mergeSourceChecks_empty_test() ->
		?assertEqual(#{}, mergeSourceChecks(#{})).

	% With default failThreshold (1), a single failure is reported immediately.
	failThreshold_default_alerts_immediately_test() ->
		OldChecks = #{<<"db-check">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 0}},
		NewChecks = #{<<"db-check">> => #{<<"ok">> => false}},
		Result = normaliseChecks(OldChecks, NewChecks, NewChecks),
		?assertEqual(false, maps:get(<<"ok">>, maps:get(<<"db-check">>, Result))),
		?assertEqual(1, maps:get(<<"consecutiveFailsCount">>, maps:get(<<"db-check">>, Result))).

	% With failThreshold 3, failures 1 and 2 hold the previous ok state.
	% On the third consecutive failure, ok flips to false.
	failThreshold_holds_until_threshold_test() ->
		NewChecks = #{<<"db-check">> => #{<<"ok">> => false, <<"failThreshold">> => 3}},
		% First failure — consecutiveFailsCount goes to 1, ok stays true (held from old)
		OldChecks1 = #{<<"db-check">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 0}},
		Result1 = normaliseChecks(OldChecks1, NewChecks, NewChecks),
		?assertEqual(true, maps:get(<<"ok">>, maps:get(<<"db-check">>, Result1))),
		?assertEqual(1, maps:get(<<"consecutiveFailsCount">>, maps:get(<<"db-check">>, Result1))),
		% Second failure — consecutiveFailsCount goes to 2, still held
		Result2 = normaliseChecks(Result1, NewChecks, NewChecks),
		?assertEqual(true, maps:get(<<"ok">>, maps:get(<<"db-check">>, Result2))),
		?assertEqual(2, maps:get(<<"consecutiveFailsCount">>, maps:get(<<"db-check">>, Result2))),
		% Third failure — consecutiveFailsCount goes to 3, now ok flips to false
		Result3 = normaliseChecks(Result2, NewChecks, NewChecks),
		?assertEqual(false, maps:get(<<"ok">>, maps:get(<<"db-check">>, Result3))),
		?assertEqual(3, maps:get(<<"consecutiveFailsCount">>, maps:get(<<"db-check">>, Result3))).

	% Recovery (ok: true) resets consecutiveFailsCount to 0.
	failThreshold_recovery_resets_count_test() ->
		OldChecks = #{<<"db-check">> => #{<<"ok">> => true, <<"consecutiveUnknownsCount">> => 0, <<"consecutiveFailsCount">> => 2, <<"failThreshold">> => 3}},
		NewChecks = #{<<"db-check">> => #{<<"ok">> => true, <<"failThreshold">> => 3}},
		Result = normaliseChecks(OldChecks, NewChecks, NewChecks),
		?assertEqual(true, maps:get(<<"ok">>, maps:get(<<"db-check">>, Result))),
		?assertEqual(0, maps:get(<<"consecutiveFailsCount">>, maps:get(<<"db-check">>, Result))).

	% Five unreadable results surface on the fifth, even if the check also has a failThreshold.
	unknowns_do_not_wait_for_failThreshold_too_test() ->
		Unreadable = #{<<"tls-certificate">> => #{<<"ok">> => unknown, <<"failThreshold">> => 2}},
		{Oks, _} = lists:mapfoldl(fun(_, Old) ->
			Result = normaliseChecks(Old, Unreadable, Unreadable),
			{maps:get(<<"ok">>, maps:get(<<"tls-certificate">>, Result)), Result}
		end, #{<<"tls-certificate">> => #{<<"ok">> => true}}, lists:seq(1, 6)),
		?assertEqual([true, true, true, true, false, false], Oks).
-endif.
