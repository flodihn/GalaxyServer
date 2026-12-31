erl -kernel -config config/dev.config -pa _build/default/lib/*/ebin +K true +P 1000000 -env ERL_MAX_PORTS 65535 -sname galaxy_srv -s galaxy_srv_app start $1
