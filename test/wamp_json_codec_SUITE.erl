-module(wamp_json_codec_SUITE).

-include_lib("eunit/include/eunit.hrl").
-include_lib("common_test/include/ct.hrl").

-compile(export_all).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
all() ->
  common:all().

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
groups() ->
  [{main, [parallel], common:tests(?MODULE)}].

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
init_per_suite(Config) ->
  _ = application:ensure_all_started(xwamp),
	application:set_env(xwamp, uri_strictness, strict, [{persistent, false}]),
  Config.

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
end_per_suite(_) ->
  ok.

%% =============================================================================
%% JSON
%% =============================================================================

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
hello_json_test(_) ->
  M = xwamp_message_builder:hello(<<"realm1">>, #{
    <<"roles">> => #{
      <<"caller">> => #{}
    }}),
  Bin = xwamp_codec:encode(M, json),

  ?assertEqual(hello, xwamp_codec:decode_message_name(Bin, json)),

  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
welcome_json_test(_) ->
  M = xwamp_message_builder:welcome(1, #{
    <<"realm">> => <<"realm1">>,
    <<"authid">> => <<"foo">>,
    <<"authrole">> => <<"default">>,
    <<"roles">> => #{
      <<"dealer">> => #{},
      <<"broker">> => #{}
    }}),
  Bin = xwamp_codec:encode(M, json),
  welcome = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
abort_json_test(_) ->
  M = xwamp_message_builder:abort(#{<<"message">> => <<"foo">>}, <<"wamp.error.foo">>),
  Bin = xwamp_codec:encode(M, json),
  abort = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
challenge_json_test(_) ->
  M = xwamp_message_builder:challenge(<<"foo">>, #{}),
  Bin = xwamp_codec:encode(M, json),
  challenge = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
authenticate_json_test(_) ->
  M = xwamp_message_builder:authenticate(<<"foo">>, #{}),
  Bin = xwamp_codec:encode(M, json),
  authenticate = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
goodbye_json_test(_) ->
  M = xwamp_message_builder:goodbye(
    #{<<"message">> => <<"The host is shutting down now.">>},
    <<"wamp.error.system_shutdown">>
  ),
  Bin = xwamp_codec:encode(M, json),
  ?assertEqual(
    goodbye,
    xwamp_codec:decode_message_name(Bin, json)
  ),
  ?assertMatch(
    [M], xwamp_codec:decode(Bin, json)
  ).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
error_json_test(_) ->
  M = xwamp_message_builder:error(0, 1, #{<<"test0">> => <<"test0">>, 
                                          <<"test1">> => <<"test1">>}, 
                                  <<"wamp.error.foo">>),
  Bin = xwamp_codec:encode(M, json),
  error = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
error_json_2_test(_) ->
  M = xwamp_message_builder:error(0, 1, #{<<"test0">> => <<"test0">>, 
                                          <<"test1">> => <<"test1">>}, 
                                <<"wamp.error.foo">>, [1,2,3,4]),
  Bin = xwamp_codec:encode(M, json),
  error = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
error_json_3_test(_) ->
  M = xwamp_message_builder:error(0, 1, 
                                #{<<"test0">> => <<"test0">>, 
                                  <<"test1">> => <<"test1">>
                                }, 
                              <<"wamp.error.foo">>, [1,2,3,4], 
                              #{<<"kwa0">> => <<"kwa0">>, 
                                <<"kwa1">> => <<"kwa1">>
                              }),
  Bin = xwamp_codec:encode(M, json),
  error = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
publish_json_test(_) ->
  M = xwamp_message_builder:publish(1, #{}, <<"xwamp.test.topic1">>),
  Bin = xwamp_codec:encode(M, json),
  publish = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
publish_json_2_test(_) ->
  M = xwamp_message_builder:publish(1, #{}, <<"xwamp.test.topic1">>),
  Bin = xwamp_codec:encode(M, json),
  publish = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
publish_json_3_test(_) ->
  M = xwamp_message_builder:publish(1, #{}, <<"xwamp.test.topic1">>, [], #{}),
  Bin = xwamp_codec:encode(M, json),
  publish = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
published_json_test(_) ->
  M = xwamp_message_builder:published(1, 2),
  Bin = xwamp_codec:encode(M, json),
  published = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
subscribe_json_test(_) ->
  M = xwamp_message_builder:subscribe(1, #{}, <<"xwamp.test.topic1">>),
  Bin = xwamp_codec:encode(M, json),
  subscribe = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
subscribed_json_test(_) ->
  M = xwamp_message_builder:subscribed(1, 3),
  Bin = xwamp_codec:encode(M, json),
  subscribed = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
unsubscribe_json_test(_) ->
  M = xwamp_message_builder:unsubscribe(1, 3),
  Bin = xwamp_codec:encode(M, json),
  unsubscribe = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
unsubscribed_json_test(_) ->
  M = xwamp_message_builder:unsubscribed(1),
  Bin = xwamp_codec:encode(M, json),
  unsubscribed = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
event_json_test(_) ->
  M = xwamp_message_builder:event(3, 2, #{}),
  Bin = xwamp_codec:encode(M, json),
  event = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
event_json_2_test(_) ->
  M = xwamp_message_builder:event(3, 2, #{}, []),
  Bin = xwamp_codec:encode(M, json),
  event = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
event_json_3_test(_) ->
  M = xwamp_message_builder:event(3, 2, #{}, [], #{}),
  Bin = xwamp_codec:encode(M, json),
  event = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
call_json_test(_) ->
  M = xwamp_message_builder:call(1, #{}, <<"xwamp.test.procedure1">>),
  Bin = xwamp_codec:encode(M, json),
  call = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
call_json_2_test(_) ->
  M = xwamp_message_builder:call(1, #{}, <<"xwamp.test.procedure1">>, []),
  Bin = xwamp_codec:encode(M, json),
  call = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
call_json_3_test(_) ->
  M = xwamp_message_builder:call(1, #{}, <<"xwamp.test.procedure1">>, [], #{}),
  Bin = xwamp_codec:encode(M, json),
  call = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
call_json_4_test(_) ->
  Args = [
    [{bar, pid_to_list(self())}]
  ],
  M0 = xwamp_message_builder:call(1, #{}, <<"foo">>, Args, #{}),
  Bin = xwamp_codec:encode(M0, json),
  call = xwamp_codec:decode_message_name(Bin, json),
  [M1] = xwamp_codec:decode(Bin, json),
  ?assertMatch(
    {call, 1, _, <<"foo">>, [#{<<"bar">> := _}],
    undefined},
    M1
  ).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
cancel_json_test(_) ->
  M = xwamp_message_builder:cancel(1, #{}),
  Bin = xwamp_codec:encode(M, json),
  cancel = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_json_test(_) ->
  M = xwamp_message_builder:result(1, #{}),
  Bin = xwamp_codec:encode(M, json),
  result = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_json_2_test(_) ->
  M = xwamp_message_builder:result(1, #{}, []),
  Bin = xwamp_codec:encode(M, json),
  result = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_json_3_test(_) ->
  M = xwamp_message_builder:result(1, #{}, [], #{}),
  Bin = xwamp_codec:encode(M, json),
  result = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
register_json_test(_) ->
  M = xwamp_message_builder:register(1, #{}, <<"xwamp.test.procedure1">>),
  Bin = xwamp_codec:encode(M, json),
  register = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
registered_json_2_test(_) ->
  M = xwamp_message_builder:registered(1, 4),
  Bin = xwamp_codec:encode(M, json),
  registered = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
unregister_json_3_test(_) ->
  M = xwamp_message_builder:unregister(1, 4),
  Bin = xwamp_codec:encode(M, json),
  unregister = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
unregistered_json_test(_) ->
  M = xwamp_message_builder:unregistered(1),
  Bin = xwamp_codec:encode(M, json),
  unregistered = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
invocation_json_test(_) ->
  M = xwamp_message_builder:invocation(1, 4, #{}),
  Bin = xwamp_codec:encode(M, json),
  invocation = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
invocation_json_2_test(_) ->
  M = xwamp_message_builder:invocation(1, 4, #{}, []),
  Bin = xwamp_codec:encode(M, json),
  invocation = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
invocation_json_3_test(_) ->
  M = xwamp_message_builder:invocation(1, 4, #{}, [], #{}),
  Bin = xwamp_codec:encode(M, json),
  invocation = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
interrupt_json_test(_) ->
  M = xwamp_message_builder:interrupt(1, #{}),
  Bin = xwamp_codec:encode(M, json),
  interrupt = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
yield_json_test(_) ->
  M = xwamp_message_builder:yield(1, #{}),
  Bin = xwamp_codec:encode(M, json),
  yield = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
yield_json_2_test(_) ->
  M = xwamp_message_builder:yield(1, #{}, []),
  Bin = xwamp_codec:encode(M, json),
  yield = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
yield_json_3_test(_) ->
  M = xwamp_message_builder:yield(1, #{}, [], #{}),
  Bin = xwamp_codec:encode(M, json),
  yield = xwamp_codec:decode_message_name(Bin, json),
  ?assertMatch([M], xwamp_codec:decode(Bin, json)).
