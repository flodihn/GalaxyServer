-module(account_util).

-include("account.hrl").

-export([
    get_timestamp/0,
    hash_email/1,
    hash_password/1,
    hash_name/1,
    encrypt/1,
    validate_password/2,
    uuid/0
    ]).

get_timestamp() ->
    {MegaSecs, Secs, MicroSecs} = now(),
    (MegaSecs*1000000 + Secs)*1000000 + MicroSecs.

hash_name(Name) ->
    hash_email(Name).

hash_email(Email) ->
    {ok, hexify(crypto:hash(sha512, Email))}.

hash_password(Password) ->
    %{ok, Salt} = bcrypt:gen_salt(),
    %{ok, Hash} = bcrypt:hashpw(Password, Salt),
    %{ok, list_to_binary(Hash)}.
    Salt = crypto:strong_rand_bytes(24),
    Hash = crypto:hash(sha512, <<Salt/binary, Password/binary>>),
    HexSalt = hexify(Salt),
    HexHash = hexify(Hash),
    {ok, <<HexSalt/binary, "$", HexHash/binary>>}.

hexify(Bin) when is_binary(Bin) ->
    << <<(hex(H)),(hex(L))>> || <<H:4,L:4>> <= Bin >>.

hex(C) when C < 10 -> $0 + C;
hex(C) -> $a + C - 10.

encrypt(Text) ->
    {ok, KeyBase64} = application:get_env(account_srv, encryption_key),
    Key = base64:decode(KeyBase64),
    IV = crypto:strong_rand_bytes(16),
    Data = crypto:crypto_one_time(aes_128_ctr, Key, IV, Text, true),
    Base64Data = base64:encode(Data),
    {ok, Base64Data}.

validate_password(PasswordFromUser, PasswordHashFromDb) ->
    {ok, PasswordHashStr} = bcrypt:hashpw(PasswordFromUser, PasswordHashFromDb),
    %% maybe rework bcrypt to return binaries.
    PasswordHashAsBinary = list_to_binary(PasswordHashStr),
    PasswordHashAsBinary =:= PasswordHashFromDb.

uuid() ->
    <<A:32, B:16, C:16, D:16, E:48>> = crypto:strong_rand_bytes(16),
    Str = io_lib:format("~8.16.0b-~4.16.0b-4~3.16.0b-~4.16.0b-~12.16.0b", 
                        [A, B, C band 16#0fff, D band 16#3fff bor 16#8000, E]),
    {ok, list_to_binary(Str)}.