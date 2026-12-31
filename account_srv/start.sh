erl -pa _build/default/lib/*/ebin +K true +P 1000000 -config config/dev.config -env ERL_MAX_PORTS 65535 -sname account_srv -s account_srv_app start $1
