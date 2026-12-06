-module(wamp_cbor_codec_SUITE).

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
%% CBOR
%% =============================================================================

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
hello_cbor_test(_) ->
  M = xwamp_message_builder:hello(<<"realm1">>, #{
    <<"roles">> => #{
      <<"caller">> => #{}
    }}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
welcome_cbor_test(_) ->
  M = xwamp_message_builder:welcome(1, #{
    <<"realm">> => <<"realm1">>,
    <<"authid">> => <<"foo">>,
    <<"authrole">> => <<"default">>,
    <<"roles">> => #{
      <<"dealer">> => #{},
      <<"broker">> => #{}
    }}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
abort_cbor_test(_) ->
  M = xwamp_message_builder:abort(#{<<"message">> => <<"foo">>}, <<"wamp.error.foo">>),
  ?assertMatch(
    [M],
    xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)
  ).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
challenge_cbor_test(_) ->
  M = xwamp_message_builder:challenge(<<"foo">>, #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
authenticate_cbor_test(_) ->
  M = xwamp_message_builder:authenticate(<<"foo">>, #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
goodbye_cbor_test(_) ->
  M = xwamp_message_builder:goodbye(
    #{<<"message">> => <<"The host is shutting down now.">>},
    <<"wamp.error.system_shutdown">>
  ),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
error_cbor_test(_) ->
  M = xwamp_message_builder:error(0, 1, #{}, <<"wamp.error.foo">>),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
error_cbor_2_test(_) ->
  M = xwamp_message_builder:error(0, 1, #{}, <<"wamp.error.foo">>, []),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
error_cbor_3_test(_) ->
  M = xwamp_message_builder:error(0, 1, #{}, <<"wamp.error.foo">>, [], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
publish_cbor_test(_) ->
  M = xwamp_message_builder:publish(1, #{}, <<"xwamp.test.topic1">>),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
publish_cbor_2_test(_) ->
  M = xwamp_message_builder:publish(1, #{}, <<"xwamp.test.topic1">>, []),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
publish_cbor_3_test(_) ->
  M = xwamp_message_builder:publish(1, #{}, <<"xwamp.test.topic1">>, [], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
published_cbor_test(_) ->
  M = xwamp_message_builder:published(1, 2),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
subscribe_cbor_test(_) ->
  M = xwamp_message_builder:subscribe(1, #{}, <<"xwamp.test.topic1">>),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
subscribed_cbor_test(_) ->
  M = xwamp_message_builder:subscribed(1, 3),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
unsubscribe_cbor_test(_) ->
  M = xwamp_message_builder:unsubscribe(1, 3),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
unsubscribed_cbor_test(_) ->
  M = xwamp_message_builder:unsubscribed(1),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
event_cbor_test(_) ->
  M = xwamp_message_builder:event(3, 2, #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
event_cbor_2_test(_) ->
  M = xwamp_message_builder:event(3, 2, #{}, []),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
event_cbor_3_test(_) ->
  M = xwamp_message_builder:event(3, 2, #{}, [], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
call_cbor_test(_) ->
  M = xwamp_message_builder:call(1, #{}, <<"xwamp.test.procedure1">>),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
call_cbor_2_test(_) ->
  M = xwamp_message_builder:call(1, #{}, <<"xwamp.test.procedure1">>, []),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
call_cbor_3_test(_) ->
  M = xwamp_message_builder:call(1, #{}, <<"xwamp.test.procedure1">>, [], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
cancel_cbor_test(_) ->
  M = xwamp_message_builder:cancel(1, #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_cbor_test(_) ->
  M = xwamp_message_builder:result(1, #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_cbor_2_test(_) ->
  M = xwamp_message_builder:result(1, #{}, []),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_cbor_3_test(_) ->
  M = xwamp_message_builder:result(1, #{}, [], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_cbor_4_test(_) ->
  M = xwamp_message_builder:result(1, #{}, [true], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_cbor_5_test(_) ->
  M = xwamp_message_builder:result(1, #{}, [false], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_cbor_6_test(_) ->
  M = xwamp_message_builder:result(1, #{}, [undefined], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_cbor_7_test(_) ->
  M = xwamp_message_builder:result(1, #{}, [#{<<"foo">> => true, <<"bar">> => <<"baz">>}], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_cbor_8_test(_) ->
  M = xwamp_message_builder:result(1, #{}, [#{foo => true, bar => baz}], #{}),
  try
    xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)
  catch
    _:{unencodable_value, _}:_Stacktrace ->
      ok;
    _:Reason:_Stacktrace ->
      error(Reason)
  end.



%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
register_cbor_test(_) ->
  M = xwamp_message_builder:register(1, #{}, <<"xwamp.test.procedure1">>),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
registered_cbor_2_test(_) ->
  M = xwamp_message_builder:registered(1, 4),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
unregister_cbor_3_test(_) ->
  M = xwamp_message_builder:unregister(1, 4),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
unregistered_cbor_test(_) ->
  M = xwamp_message_builder:unregistered(1),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
invocation_cbor_test(_) ->
  M = xwamp_message_builder:invocation(1, 4, #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
invocation_cbor_2_test(_) ->
  M = xwamp_message_builder:invocation(1, 4, #{}, []),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
invocation_cbor_3_test(_) ->
  M = xwamp_message_builder:invocation(1, 4, #{}, [], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
interrupt_cbor_test(_) ->
  M = xwamp_message_builder:interrupt(1, #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
yield_cbor_test(_) ->
  M = xwamp_message_builder:yield(1, #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
yield_cbor_2_test(_) ->
  M = xwamp_message_builder:yield(1, #{}, []),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
yield_cbor_3_test(_) ->
  M = xwamp_message_builder:yield(1, #{}, [], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, cbor), cbor)).