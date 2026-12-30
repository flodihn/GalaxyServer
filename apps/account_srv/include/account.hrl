-record(account, {
    uuid,
    username,
    email_hash,
    encrypted_email,
    password_hash,
    server_secret,
    client_part_secret,
    server_privkey,
    client_pubkey,
    creation_time,
    deleted = false,
    data = <<"{}">>
}).

-record(account_character, {
    uuid,
    account_uid,
    call_sign,
    first_name,
    last_name,
    faction
}).