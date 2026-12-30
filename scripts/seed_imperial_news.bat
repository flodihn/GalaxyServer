@echo off
setlocal
cd /d "%~dp0.."
cd apps\comms_srv
call rebar3 compile
cd ..\..
copy /Y "apps\comms_srv\_build\default\lib\comms_srv\ebin\*" "_build\default\lib\comms_srv\ebin\"
erl -noshell -pa "apps/comms_srv/_build/default/lib/comms_srv/ebin" -s comms_news_seed run -s init stop