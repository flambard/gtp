-module(gtp_port_exit_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("gtp.hrl").

%%
%% An engine that exits (or crashes) must not leave the controller waiting forever.
%% The engines here are shell scripts.
%%

engine_exits_during_command_test() ->
    Controller = start_engine("read line; exit 1"),
    {error, {transport_receive, eof}} =
        gtp_controller_channel:send_command(Controller, #protocol_version{}, [
            {timeout, infinity}
        ]).

command_after_engine_exit_test() ->
    Controller = start_engine("read line; exit 1"),
    {error, _} = gtp_controller_channel:send_command(Controller, #protocol_version{}),
    {error, {transport_send, closed}} =
        gtp_controller_channel:send_command(Controller, #protocol_version{}).

response_before_engine_exit_test() ->
    Controller = start_engine("read line; printf '= 2\\n\\n'; exit 0"),
    {ok, #success{values = #{version_number := 2}}} =
        gtp_controller_channel:send_command(Controller, #protocol_version{}).

start_engine(Script) ->
    {ok, Connection} = gtp_port_io_server:start_link(),
    ok = gtp_port_io_server:open_port(Connection, {spawn_executable, "/bin/sh"}, [
        {args, ["-c", Script]}
    ]),
    {ok, Controller} = gtp_controller_channel:start_link(Connection, []),
    Controller.
