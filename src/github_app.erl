-module(github_app).
% Mints read-only GitHub App installation tokens.
% Secret handling: the PEM is read and used only inside sign/1, tokens are passed
% around wrapped in a fun (so stack traces can't print them), and no error term
% from a function which handled either is ever returned or logged.
-export([credentialsConfigured/0, mintToken/0, request/4]).
-include_lib("eunit/include/eunit.hrl").
-include_lib("public_key/include/public_key.hrl").

-define(API, "https://api.github.com").
-define(OWNER, <<"lucas42">>).

credentialsConfigured() ->
	os:getenv("GITHUB_APP_ID", "") =/= "" andalso os:getenv("GITHUB_APP_PEM", "") =/= "".

% Returns {ok, TokenFun, ExpiresAtSeconds} or {error, Reason}.
mintToken() ->
	try
		Jwt = sign(erlang:system_time(second)),
		Installations = apiRequest(get, "/app/installations", Jwt, none, 200),
		[Id | _] = [I || #{<<"id">> := I, <<"account">> := #{<<"login">> := Login}} <- Installations, Login =:= ?OWNER],
		Body = jiffy:encode(#{<<"permissions">> => #{<<"metadata">> => <<"read">>, <<"statuses">> => <<"read">>}}),
		#{<<"token">> := Token, <<"expires_at">> := ExpiresAt} =
			apiRequest(post, "/app/installations/" ++ integer_to_list(Id) ++ "/access_tokens", Jwt, Body, 201),
		{ok, fun() -> Token end, calendar:rfc3339_to_system_time(binary_to_list(ExpiresAt))}
	catch
		throw:{github_app, Reason} -> {error, Reason};
		_:_ -> {error, "Unable to mint GitHub installation token (check GITHUB_APP_ID, GITHUB_APP_PEM and that the App is installed)"}
	end.

sign(Now) ->
	try
		% Strips the armour and all whitespace, so copes with newlines flattened to spaces.
		Base64 = re:replace(os:getenv("GITHUB_APP_PEM"), "-----[A-Z ]+-----|\\\\n|\\s", "", [global, {return, binary}]),
		Key = public_key:der_decode('RSAPrivateKey', base64:decode(Base64)),
		Claims = #{<<"iss">> => list_to_binary(os:getenv("GITHUB_APP_ID")), <<"iat">> => Now - 60, <<"exp">> => Now + 540},
		Input = <<(encode(#{<<"alg">> => <<"RS256">>, <<"typ">> => <<"JWT">>}))/binary, ".", (encode(Claims))/binary>>,
		Signature = base64url(public_key:sign(Input, sha256, Key)),
		Jwt = <<Input/binary, ".", Signature/binary>>,
		fun() -> Jwt end
	catch
		_:_ -> throw({github_app, "Unable to sign JWT (is GITHUB_APP_PEM a valid RSA private key?)"})
	end.

encode(Map) ->
	base64url(iolist_to_binary(jiffy:encode(Map))).

base64url(Binary) ->
	base64:encode(Binary, #{mode => urlsafe, padding => false}).

apiRequest(Method, Path, Jwt, Body, ExpectedStatus) ->
	case request(Method, ?API ++ Path, Jwt, Body) of
		{ok, ExpectedStatus, ResponseBody} -> jiffy:decode(ResponseBody, [return_maps]);
		{ok, Status, _} -> throw({github_app, "GitHub returned HTTP " ++ integer_to_list(Status) ++ " for " ++ Path});
		{error, Reason} -> throw({github_app, Reason})
	end.

% Authenticated HTTPS request. Auth is a fun returning the bearer credential.
request(Method, Url, Auth, Body) ->
	try
		Headers = [
			{"Authorization", "Bearer " ++ binary_to_list(Auth())},
			{"Accept", "application/vnd.github+json"},
			{"User-Agent", os:getenv("SYSTEM", "lucos_monitoring")}
		],
		Request = case Body of
			none -> {Url, Headers};
			_ -> {Url, Headers, "application/json", Body}
		end,
		SslOptions = [{verify, verify_peer}, {cacerts, public_key:cacerts_get()},
			{customize_hostname_check, [{match_fun, public_key:pkix_verify_hostname_match_fun(https)}]}],
		case httpc:request(Method, Request, [{timeout, timer:seconds(15)}, {autoredirect, false}, {ssl, SslOptions}], [{body_format, binary}]) of
			{ok, {{_, Status, _}, _, ResponseBody}} -> {ok, Status, ResponseBody};
			{error, timeout} -> {error, "Timed out contacting GitHub"};
			{error, _} -> {error, "Transport error contacting GitHub"}
		end
	catch
		_:_ -> {error, "Unexpected failure making a request to GitHub"}
	end.

-ifdef(TEST).
	test_key() ->
		Key = public_key:generate_key({rsa, 2048, 65537}),
		{Key, public_key:pem_encode([public_key:pem_entry_encode('RSAPrivateKey', Key)])}.

	% Signs with the given PEM in the environment and checks signature and claims.
	verify_jwt(Key, Pem) ->
		os:putenv("GITHUB_APP_ID", "12345"),
		os:putenv("GITHUB_APP_PEM", binary_to_list(Pem)),
		[Header, Claims, Signature] = binary:split((sign(1000))(), <<".">>, [global]),
		#'RSAPrivateKey'{modulus = N, publicExponent = E} = Key,
		?assert(public_key:verify(<<Header/binary, ".", Claims/binary>>, sha256,
			base64:decode(Signature, #{mode => urlsafe, padding => false}), #'RSAPublicKey'{modulus = N, publicExponent = E})),
		?assertEqual(#{<<"iss">> => <<"12345">>, <<"iat">> => 940, <<"exp">> => 1540},
			jiffy:decode(base64:decode(Claims, #{mode => urlsafe, padding => false}), [return_maps])),
		os:unsetenv("GITHUB_APP_ID"),
		os:unsetenv("GITHUB_APP_PEM").

	sign_test() ->
		{Key, Pem} = test_key(),
		verify_jwt(Key, Pem).

	sign_flattened_pem_test() ->
		{Key, Pem} = test_key(),
		verify_jwt(Key, binary:replace(Pem, <<"\n">>, <<" ">>, [global])).

	bad_pem_error_does_not_contain_it_test() ->
		os:putenv("GITHUB_APP_ID", "12345"),
		os:putenv("GITHUB_APP_PEM", "not-a-key-SECRETMARKER"),
		{error, Reason} = mintToken(),
		?assertEqual(nomatch, string:find(Reason, "SECRETMARKER")),
		os:unsetenv("GITHUB_APP_ID"),
		os:unsetenv("GITHUB_APP_PEM").

	credentials_absent_test() ->
		os:unsetenv("GITHUB_APP_ID"),
		os:unsetenv("GITHUB_APP_PEM"),
		?assertNot(credentialsConfigured()).
-endif.
