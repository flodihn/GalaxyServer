erl -kernel -config config/dev.config -pa _build/default/lib/*/ebin -pa ../test_lib/ebin +K true +P 1000000 -env ERL_MAX_PORTS 65535 -sname sws_web -s sws_web_app start $1
