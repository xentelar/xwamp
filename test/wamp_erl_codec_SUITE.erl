-module(wamp_erl_codec_SUITE).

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
%% ERL
%% =============================================================================

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
hello_erl_test(_) ->
  M = xwamp_message_builder:hello(<<"realm1">>, #{
    <<"roles">> => #{
      <<"caller">> => #{}
    }}),
  Bin = xwamp_codec:encode(M, erl),
  
  ?assertEqual(hello, xwamp_codec:decode_message_name(Bin, erl)),

  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
welcome_erl_test(_) ->
  M = xwamp_message_builder:welcome(1, #{
    <<"realm">> => <<"realm1">>,
    <<"authid">> => <<"foo">>,
    <<"authrole">> => <<"default">>,
    <<"roles">> => #{
      <<"dealer">> => #{},
      <<"broker">> => #{}
    }}),
  Bin = xwamp_codec:encode(M, erl),
  welcome = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
welcome_erl_test_2(_) ->
  M = xwamp_message_builder:welcome(1, #{
    roles => #{
      dealer => #{},
      broker => #{}
    }}),
  Bin = xwamp_codec:encode(M, erl),
  welcome = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
abort_erl_test(_) ->
  M = xwamp_message_builder:abort(#{<<"message">> => <<"foo">>}, <<"wamp.error.foo">>),
  Bin = xwamp_codec:encode(M, erl),
  abort = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
challenge_erl_test(_) ->
  M = xwamp_message_builder:challenge(<<"foo">>, #{}),
  Bin = xwamp_codec:encode(M, erl),
  challenge = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
authenticate_erl_test(_) ->
  M = xwamp_message_builder:authenticate(<<"foo">>, #{}),
  Bin = xwamp_codec:encode(M, erl),
  authenticate = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
goodbye_erl_test(_) ->
  M = xwamp_message_builder:goodbye(
    #{<<"message">> => <<"The host is shutting down now.">>},
    <<"wamp.error.system_shutdown">>
  ),
  Bin = xwamp_codec:encode(M, erl),
  goodbye = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
error_erl_test(_) ->
  M = xwamp_message_builder:error(0, 1, #{}, <<"wamp.error.foo">>),
  Bin = xwamp_codec:encode(M, erl),
  error = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
error_erl_2_test(_) ->
  M = xwamp_message_builder:error(0, 1, #{}, <<"wamp.error.foo">>, []),
  Bin = xwamp_codec:encode(M, erl),
  error = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
error_erl_3_test(_) ->
  M = xwamp_message_builder:error(0, 1, #{}, <<"wamp.error.foo">>, [], #{}),
  Bin = xwamp_codec:encode(M, erl),
  error = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
publish_erl_test(_) ->
  M = xwamp_message_builder:publish(1, #{}, <<"xwamp.test.topic1">>),
  Bin = xwamp_codec:encode(M, erl),
  publish = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
publish_erl_2_test(_) ->
  M = xwamp_message_builder:publish(1, #{}, <<"xwamp.test.topic1">>, []),
  Bin = xwamp_codec:encode(M, erl),
  publish = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
publish_erl_3_test(_) ->
  M = xwamp_message_builder:publish(1, #{}, <<"xwamp.test.topic1">>, [], #{}),
  Bin = xwamp_codec:encode(M, erl),
  publish = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
published_erl_test(_) ->
  M = xwamp_message_builder:published(1, 2),
  Bin = xwamp_codec:encode(M, erl),
  published = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
subscribe_erl_test(_) ->
  M = xwamp_message_builder:subscribe(1, #{}, <<"xwamp.test.topic1">>),
  Bin = xwamp_codec:encode(M, erl),
  subscribe = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
subscribed_erl_test(_) ->
  M = xwamp_message_builder:subscribed(1, 3),
  Bin = xwamp_codec:encode(M, erl),
  subscribed = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
unsubscribe_erl_test(_) ->
  M = xwamp_message_builder:unsubscribe(1, 3),
  Bin = xwamp_codec:encode(M, erl),
  unsubscribe = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
unsubscribed_erl_test(_) ->
  M = xwamp_message_builder:unsubscribed(1),
  Bin = xwamp_codec:encode(M, erl),
  unsubscribed = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
event_erl_test(_) ->
  M = xwamp_message_builder:event(3, 2, #{}),
  Bin = xwamp_codec:encode(M, erl),
  event = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
event_erl_2_test(_) ->
  M = xwamp_message_builder:event(3, 2, #{}, []),
  Bin = xwamp_codec:encode(M, erl),
  event = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
event_erl_3_test(_) ->
  M = xwamp_message_builder:event(3, 2, #{}, [], #{}),
  Bin = xwamp_codec:encode(M, erl),
  event = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
call_erl_test(_) ->
  M = xwamp_message_builder:call(1, #{}, <<"xwamp.test.procedure1">>),
  Bin = xwamp_codec:encode(M, erl),
  call = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
call_erl_2_test(_) ->
  M = xwamp_message_builder:call(1, #{}, <<"xwamp.test.procedure1">>, []),
  Bin = xwamp_codec:encode(M, erl),
  call = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
call_erl_3_test(_) ->
  M = xwamp_message_builder:call(1, #{}, <<"xwamp.test.procedure1">>, [], #{}),
  Bin = xwamp_codec:encode(M, erl),
  call = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
call_erl_4_test(_) ->
  Args = [
    [{bar, self()}]
  ],
  M0 = xwamp_message_builder:call(1, #{}, <<"foo">>, Args, #{}),
  Bin = xwamp_codec:encode(M0, erl),
  call = xwamp_codec:decode_message_name(Bin, erl),
  [M1] = xwamp_codec:decode(Bin, erl),
  ?assertMatch(
    {call, 1, _, <<"foo">>, [#{<<"bar">> := _}],
    undefined},
    M1
  ).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
cancel_erl_test(_) ->
  M = xwamp_message_builder:cancel(1, #{}),
  Bin = xwamp_codec:encode(M, erl),
  cancel = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_erl_test(_) ->
  M = xwamp_message_builder:result(1, #{}),
  Bin = xwamp_codec:encode(M, erl),
  result = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_erl_2_test(_) ->
  M = xwamp_message_builder:result(1, #{}, []),
  Bin = xwamp_codec:encode(M, erl),
  result = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_erl_3_test(_) ->
  M = xwamp_message_builder:result(1, #{}, [], #{}),
  Bin = xwamp_codec:encode(M, erl),
  result = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_erl_4_test(_) ->
  Arg = #{
    a => undefined,
    b => true,
    c => false,
    d => hello,
    e => #{
      a => undefined,
      b => true,
      c => false,
      d => hello,
      e => #{
        a => undefined,
        b => true,
        c => false,
        d => hello
      }
    }
  },
  M = xwamp_message_builder:result(1, #{}, [Arg], #{}),
  Bin = xwamp_codec:encode(M, erl),
  ExpectedArg = #{
    <<"a">> => undefined,
    <<"b">> => true,
    <<"c">> => false,
    <<"d">> => <<"hello">>,
    <<"e">> => #{
      <<"a">> => undefined,
      <<"b">> => true,
      <<"c">> => false,
      <<"d">> => <<"hello">>,
      <<"e">> => #{
        <<"a">> => undefined,
        <<"b">> => true,
        <<"c">> => false,
        <<"d">> => <<"hello">>
      }
    }
  },
  [{result, 1, #{}, [ResultArg], undefined}] = xwamp_codec:decode(Bin, erl),
  ?assertEqual(
    ExpectedArg,
    ResultArg
  ).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
register_erl_test(_) ->
  M = xwamp_message_builder:register(1, #{}, <<"xwamp.test.procedure1">>),
  Bin = xwamp_codec:encode(M, erl),
  register = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
registered_erl_2_test(_) ->
  M = xwamp_message_builder:registered(1, 4),
  Bin = xwamp_codec:encode(M, erl),
  registered = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
unregister_erl_3_test(_) ->
  M = xwamp_message_builder:unregister(1, 4),
  Bin = xwamp_codec:encode(M, erl),
  unregister = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
unregistered_erl_test(_) ->
  M = xwamp_message_builder:unregistered(1),
  Bin = xwamp_codec:encode(M, erl),
  unregistered = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
invocation_erl_test(_) ->
  M = xwamp_message_builder:invocation(1, 4, #{}),
  Bin = xwamp_codec:encode(M, erl),
  invocation = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
invocation_erl_2_test(_) ->
  M = xwamp_message_builder:invocation(1, 4, #{}, []),
  Bin = xwamp_codec:encode(M, erl),
  invocation = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
invocation_erl_3_test(_) ->
  M = xwamp_message_builder:invocation(1, 4, #{}, [], #{}),
  Bin = xwamp_codec:encode(M, erl),
  invocation = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
interrupt_erl_test(_) ->
  M = xwamp_message_builder:interrupt(1, #{}),
  Bin = xwamp_codec:encode(M, erl),
  interrupt = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
yield_erl_test(_) ->
  M = xwamp_message_builder:yield(1, #{}),
  Bin = xwamp_codec:encode(M, erl),
  yield = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
yield_erl_2_test(_) ->
  M = xwamp_message_builder:yield(1, #{}, []),
  Bin = xwamp_codec:encode(M, erl),
  yield = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
yield_erl_3_test(_) ->
  M = xwamp_message_builder:yield(1, #{}, [], #{}),
  Bin = xwamp_codec:encode(M, erl),
  yield = xwamp_codec:decode_message_name(Bin, erl),
  ?assertMatch([M], xwamp_codec:decode(Bin, erl)).