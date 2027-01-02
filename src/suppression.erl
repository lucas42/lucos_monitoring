-module(suppression).
-export([handle/4, checkAuth/2, acceptedScopes/1]).

% Parses CLIENT_KEYS (semicolon-separated "name=key" or "name=key|scope1,scope2" entries)
% into {Key, Scopes} pairs. Scopes is the atom unscoped when the entry has no "|".
parseClientKeys(ClientKeysStr) ->
	lists:filtermap(
		fun (Entry) ->
			case string:split(Entry, "=", leading) of
				[_Name, Value] ->
					case string:split(Value, "|", leading) of
						[[] | _] -> false;
						[Key] -> {true, {Key, unscoped}};
						[Key, Scopes] -> {true, {Key, string:tokens(Scopes, ",")}}
					end;
				_ -> false
			end
		end,
		string:tokens(ClientKeysStr, ";")
	).

% Which scopes open a /suppress/* route
acceptedScopes("/suppress/clear") -> ["webhook", "monitoring:suppress"];
acceptedScopes(_Path) -> ["monitoring:suppress"].

% Hashes first, so that the comparison is constant-time whatever the lengths
keyMatches(Key, Token) ->
	crypto:hash_equals(crypto:hash(sha256, Key), crypto:hash(sha256, Token)).

% Checks the Authorization: Bearer header against CLIENT_KEYS env var.
% A key with no scopes opens every route; a scoped key needs one of AcceptedScopes.
% Returns ok, {error, unauthorized} (unknown or no key) or {error, forbidden}.
checkAuth(Headers, AcceptedScopes) ->
	case maps:get('Authorization', Headers, "") of
		"Bearer " ++ Token ->
			Entries = parseClientKeys(os:getenv("CLIENT_KEYS", "")),
			case [Scopes || {Key, Scopes} <- Entries, keyMatches(Key, Token)] of
				[] -> {error, unauthorized};
				Matched ->
					Allowed = fun (Scopes) ->
						Scopes =:= unscoped orelse lists:any(fun (Scope) -> lists:member(Scope, AcceptedScopes) end, Scopes)
					end,
					case lists:any(Allowed, Matched) of
						true -> ok;
						false -> {error, forbidden}
					end
			end;
		_ -> {error, unauthorized}
	end.


% Handles all /suppress/* routes. Returns {StatusCode, ContentType, Body}.
handle(Path, Method, Body, StatePid) ->
	case Path of
		"/suppress/clear" ->
			case Method of
				'POST' ->
					try jiffy:decode(Body, [return_maps]) of
						#{<<"systemDeployed">> := System} ->
							gen_server:call(StatePid, {unsuppress, binary_to_list(System)}),
							{204, "text/plain", ""};
						_ ->
							{400, "text/plain", "Missing systemDeployed field"}
					catch
						_:_ ->
							{400, "text/plain", "Invalid JSON body"}
					end;
				_ ->
					{405, "text/plain", "Method Not Allowed"}
			end;
		_ ->
			case string:prefix(Path, "/suppress/") of
				nomatch ->
					nomatch;
				System ->
					case Method of
						'PUT' ->
							case gen_server:call(StatePid, {suppress, System}) of
								ok ->
									{204, "text/plain", ""};
								{error, not_found} ->
									{404, "text/plain", "System not found"}
							end;
						'DELETE' ->
							gen_server:call(StatePid, {unsuppress, System}),
							{204, "text/plain", ""};
						_ ->
							{405, "text/plain", "Method Not Allowed"}
					end
			end
	end.

-ifdef(TEST).
	-include_lib("eunit/include/eunit.hrl").

	checkAuth_no_client_keys_configured_test() ->
		% When CLIENT_KEYS is not set, all requests pass (no auth enforced)
		os:unsetenv("CLIENT_KEYS"),
		?assertEqual({error, unauthorized}, checkAuth(#{}, ["monitoring:suppress"])),
		?assertEqual({error, unauthorized}, checkAuth(#{'Authorization' => "Bearer sometoken"}, ["monitoring:suppress"])).

	checkAuth_valid_token_test() ->
		os:putenv("CLIENT_KEYS", "lucos_deploy_orb=mysecrettoken"),
		?assertEqual(ok, checkAuth(#{'Authorization' => "Bearer mysecrettoken"}, ["monitoring:suppress"])),
		os:unsetenv("CLIENT_KEYS").

	checkAuth_missing_header_test() ->
		os:putenv("CLIENT_KEYS", "lucos_deploy_orb=mysecrettoken"),
		?assertEqual({error, unauthorized}, checkAuth(#{}, ["monitoring:suppress"])),
		os:unsetenv("CLIENT_KEYS").

	checkAuth_wrong_token_test() ->
		os:putenv("CLIENT_KEYS", "lucos_deploy_orb=mysecrettoken"),
		?assertEqual({error, unauthorized}, checkAuth(#{'Authorization' => "Bearer wrongtoken"}, ["monitoring:suppress"])),
		os:unsetenv("CLIENT_KEYS").

	checkAuth_no_bearer_prefix_test() ->
		os:putenv("CLIENT_KEYS", "lucos_deploy_orb=mysecrettoken"),
		?assertEqual({error, unauthorized}, checkAuth(#{'Authorization' => "mysecrettoken"}, ["monitoring:suppress"])),
		os:unsetenv("CLIENT_KEYS").

	checkAuth_multiple_client_keys_test() ->
		% Multiple keys in CLIENT_KEYS — any valid key passes
		os:putenv("CLIENT_KEYS", "client_a=tokenA;client_b=tokenB"),
		?assertEqual(ok, checkAuth(#{'Authorization' => "Bearer tokenA"}, ["monitoring:suppress"])),
		?assertEqual(ok, checkAuth(#{'Authorization' => "Bearer tokenB"}, ["monitoring:suppress"])),
		?assertEqual({error, unauthorized}, checkAuth(#{'Authorization' => "Bearer tokenC"}, ["monitoring:suppress"])),
		os:unsetenv("CLIENT_KEYS").

	checkAuth_token_with_equals_sign_test() ->
		% Token values containing = (e.g. base64-encoded) must be handled correctly —
		% parseClientKeys must split on the first = only, not every =
		os:putenv("CLIENT_KEYS", "lucos_deploy_orb=abc123=="),
		?assertEqual(ok, checkAuth(#{'Authorization' => "Bearer abc123=="}, ["monitoring:suppress"])),
		?assertEqual({error, unauthorized}, checkAuth(#{'Authorization' => "Bearer abc123"}, ["monitoring:suppress"])),
		os:unsetenv("CLIENT_KEYS").

	checkAuth_scoped_keys_test() ->
		os:putenv("CLIENT_KEYS", "a=right|webhook,other;b=wrong|other;c=empty|"),
		Check = fun(Token) -> checkAuth(#{'Authorization' => "Bearer " ++ Token}, ["webhook", "monitoring:suppress"]) end,
		?assertEqual(ok, Check("right")),
		?assertEqual({error, forbidden}, Check("wrong")),
		?assertEqual({error, forbidden}, Check("empty")),
		?assertEqual({error, unauthorized}, Check("right|webhook,other")),
		?assertEqual({error, unauthorized}, Check("wrong|other")),
		?assertEqual({error, unauthorized}, Check("empty|")),
		os:unsetenv("CLIENT_KEYS").

	checkAuth_empty_key_is_ignored_test() ->
		os:putenv("CLIENT_KEYS", "a=;b=|webhook"),
		?assertEqual({error, unauthorized}, checkAuth(#{'Authorization' => "Bearer "}, ["webhook"])),
		os:unsetenv("CLIENT_KEYS").

-endif.
