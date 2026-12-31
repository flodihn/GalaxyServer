-record(account, {
    uid,
    email_hash,
    encrypted_email,
    password_hash,
    json_data,
    server_secret,
    client_part_secret,
    server_privkey,
    client_pubkey,
    creation_time,
    characters}).

