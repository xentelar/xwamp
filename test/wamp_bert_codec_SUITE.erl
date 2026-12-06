-module(wamp_bert_codec_SUITE).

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
%% BERT
%% =============================================================================

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
hello_bert_test(_) ->
  M = xwamp_message_builder:hello(<<"realm1">>, #{
    <<"roles">> => #{
      <<"caller">> => #{}
    }}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
welcome_bert_test(_) ->
  M = xwamp_message_builder:welcome(1, #{
    <<"realm">> => <<"realm1">>,
    <<"authid">> => <<"foo">>,
    <<"authrole">> => <<"default">>,
    <<"roles">> => #{
      <<"dealer">> => #{},
      <<"broker">> => #{}
    }}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
abort_bert_test(_) ->
  M = xwamp_message_builder:abort(#{<<"message">> => <<"foo">>}, <<"wamp.error.foo">>),
  ?assertMatch(
    [M],
    xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)
  ).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
challenge_bert_test(_) ->
  M = xwamp_message_builder:challenge(<<"foo">>, #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
authenticate_bert_test(_) ->
  M = xwamp_message_builder:authenticate(<<"foo">>, #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
goodbye_bert_test(_) ->
  M = xwamp_message_builder:goodbye(
    #{<<"message">> => <<"The host is shutting down now.">>},
    <<"wamp.error.system_shutdown">>
  ),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
error_bert_test(_) ->
  M = xwamp_message_builder:error(0, 1, #{}, <<"wamp.error.foo">>),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
error_bert_2_test(_) ->
  M = xwamp_message_builder:error(0, 1, #{}, <<"wamp.error.foo">>, []),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
error_bert_3_test(_) ->
  M = xwamp_message_builder:error(0, 1, #{}, <<"wamp.error.foo">>, [], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
publish_bert_test(_) ->
  M = xwamp_message_builder:publish(1, #{}, <<"xwamp.test.topic1">>),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
publish_bert_2_test(_) ->
  M = xwamp_message_builder:publish(1, #{}, <<"xwamp.test.topic1">>, []),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
publish_bert_3_test(_) ->
  M = xwamp_message_builder:publish(1, #{}, <<"xwamp.test.topic1">>, [], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
published_bert_test(_) ->
  M = xwamp_message_builder:published(1, 2),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
subscribe_bert_test(_) ->
  M = xwamp_message_builder:subscribe(1, #{}, <<"xwamp.test.topic1">>),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
subscribed_bert_test(_) ->
  M = xwamp_message_builder:subscribed(1, 3),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
unsubscribe_bert_test(_) ->
  M = xwamp_message_builder:unsubscribe(1, 3),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
unsubscribed_bert_test(_) ->
  M = xwamp_message_builder:unsubscribed(1),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
event_bert_test(_) ->
  M = xwamp_message_builder:event(3, 2, #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
event_bert_2_test(_) ->
  M = xwamp_message_builder:event(3, 2, #{}, []),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
event_bert_3_test(_) ->
  M = xwamp_message_builder:event(3, 2, #{}, [], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
call_bert_test(_) ->
  M = xwamp_message_builder:call(1, #{}, <<"xwamp.test.procedure1">>),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
call_bert_2_test(_) ->
  M = xwamp_message_builder:call(1, #{}, <<"xwamp.test.procedure1">>, []),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
call_bert_3_test(_) ->
  M = xwamp_message_builder:call(1, #{}, <<"xwamp.test.procedure1">>, [], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
cancel_bert_test(_) ->
  M = xwamp_message_builder:cancel(1, #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_bert_test(_) ->
  M = xwamp_message_builder:result(1, #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_bert_2_test(_) ->
  M = xwamp_message_builder:result(1, #{}, []),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_bert_3_test(_) ->
  M = xwamp_message_builder:result(1, #{}, [], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_bert_4_test(_) ->
  M = xwamp_message_builder:result(1, #{}, [true], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_bert_5_test(_) ->
  M = xwamp_message_builder:result(1, #{}, [false], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_bert_6_test(_) ->
  M = xwamp_message_builder:result(1, #{}, [undefined], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
result_bert_7_test(_) ->
  M = xwamp_message_builder:result(1, #{}, [#{foo => true, bar => baz}], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
register_bert_test(_) ->
  M = xwamp_message_builder:register(1, #{}, <<"xwamp.test.procedure1">>),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
registered_bert_2_test(_) ->
  M = xwamp_message_builder:registered(1, 4),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
unregister_bert_3_test(_) ->
  M = xwamp_message_builder:unregister(1, 4),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
unregistered_bert_test(_) ->
  M = xwamp_message_builder:unregistered(1),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
invocation_bert_test(_) ->
  M = xwamp_message_builder:invocation(1, 4, #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
invocation_bert_2_test(_) ->
  M = xwamp_message_builder:invocation(1, 4, #{}, []),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
invocation_bert_3_test(_) ->
  M = xwamp_message_builder:invocation(1, 4, #{}, [], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
interrupt_bert_test(_) ->
  M = xwamp_message_builder:interrupt(1, #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
yield_bert_test(_) ->
  M = xwamp_message_builder:yield(1, #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
yield_bert_2_test(_) ->
  M = xwamp_message_builder:yield(1, #{}, []),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).

%% -----------------------------------------------------------------------------
%% @doc
%% @end
%% -----------------------------------------------------------------------------
yield_bert_3_test(_) ->
  M = xwamp_message_builder:yield(1, #{}, [], #{}),
  ?assertMatch([M], xwamp_codec:decode(xwamp_codec:encode(M, bert), bert)).