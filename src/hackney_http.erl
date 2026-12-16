%%% -*- erlang -*-
%%%
%%% This file is part of hackney_lib released under the Apache 2 license.
%%% See the NOTICE for more information.
%%%
%%% Copyright (c) 2011-2012, Loïc Hoguin <essen@ninenines.eu>
%%% Copyright (c) 2013-2015 Benoit Chesneau
%%%
%%% @doc HTTP parser in pure Erlang
%%% This parser is able to parse HTTP responses and requests in a
%%% streaming fashion. If not set it will be autodetect the type of
%%% binary parsed, if it's a request or a response.
%%%
%%% Internally it is keeping a buffer for intermediary steps but don't
%%% keep any state in memory.
%%%
%%%
%%% The first time you initialise a parser using `hackney_http:parser/0'
%%% or `hackney_http:parser/1' you will receive an opaque record You can
%%% then process it using the function `hackney_http:execute/2'.
%%%
%%% Each steps will return the status, some data and the new parser that
%%% you can process later with `hackney_http:execute/2' when
%%% `{more, ...}'  is returnned or `hackney_http:execute/1' in other
%%% cases:
%%% <ul>
%%%  <li>`{response, http_version(), status(), http_reason(), parser()}':
%%% when the first line of a response is parsed</li>
%%%  <li>`{request, http_version(), http_method(), uri(), parser()}':
%%% when the first line of a request (on servers) is parsed</li>
%%%  <li>`{more, parser()}': when the parser need more
%%% data. The new data should be passed to `hackney_http:execute/2' with
%%% the new parser() state received.</li>
%%%  <li>`{header, {Name :: binary(), Value :: binary()}, parser()}':
%%% when an header has been parsed. To continue the parsing you must
%%% call the given `parser()' with `hackney_http:execute/1'.</li>
%%%  <li>`{headers_complete, parser()}' : when all headers have been parsed.
%%% To continue the parsing you must call the given `parser()' state
%%% with `hackney_http:execute/1'.</li>
%%%  <li>`{more, parser(), binary()}': on body, when
%%% the parser need more data. The new data should be passed to
%%% `hackney_http:execute/2' (with `parser()' ) when received. The binary at the end of the
%%% tuple correspond to the actual buffer of the parser. It may be used
%%% for other purpose, like start to parse a new request on pipeline
%%% connections, for a proxy...</li>
%%%  <li>`{ok, binary(), parser()}': on body, when a chunk has been
%%% parsed. To continue the parsing you must call
%%% `hackney_http:execute/1' with the given `parser()'.</li>
%%%  <li>`{done, binary()}': when the parsing is done. The binary
%%% given correpond to the non parsed part of the internal buffer.</li>
%%%  <li>`{error, term{}}': when an error happen</li>
%%% </ul>

-module(hackney_http).

-export([parser/0, parser/1]).
-export([execute/1, execute/2]).
-export([get/2]).
-export([parse_response_version/2]).
-export([parse_content_length/1]).

-include("hackney_lib.hrl").

%% Local bounds on a chunk-size line (RFC 9112 7.1 sets none): its length
%% with extensions, and the hex digits of the size (16 is 2^64 - 1).
-define(MAX_CHUNK_LINE, 4096).
-define(MAX_CHUNK_SIZE_DIGITS, 16).
%% Digits allowed in a Content-Length: 19 covers any body up to 9.9 EB and
%% keeps a server from making the parser convert a huge number.
-define(MAX_CONTENT_LENGTH_DIGITS, 19).


-type parser() :: #hparser{}.
-export_type([parser/0]).

-type http_version() :: {integer(), integer()}.
-type status() :: integer().
-type http_reason() :: binary().
-type http_method() :: binary().
-type uri() :: binary().
-type body_result() :: {more, parser(), binary()}
| {ok, binary(), parser()}
| {done, binary()}
| done.

-type header_result() :: {headers_complete, parser()}
| {header, {binary(), binary()}, parser()}.

-type parser_result() ::
{response, http_version(), status(), http_reason(), parser()}
| {request, http_method(), uri(), http_version(), parser()}
| {more, parser()}
| header_result()
| body_result()
| {error, term()}.

-type parser_option() :: request | response | auto
| {max_empty_lines, integer()}
| {max_line_length, integer()}
| {max_header_size, non_neg_integer() | infinity}
| {max_headers, non_neg_integer() | infinity}.

-type parser_options() :: [parser_option()].


%% @doc Create a new HTTP parser. The parser will autodetect if the parded
%% binary is a response or a request.
-spec parser() -> parser().
parser() ->
  parser([]).

%% @doc create a new HTTP parser with options. By default the type of
%% parsed binary will be detected.
%%
%% Available options:
%% <ul>
%%  <li>`auto' : autodetect if the binary parsed is a response or a
%%  request (default).</li>
%%  <li>`response': set the parser to parse a response</li>
%%  <li>`request': set the parser to parse a request (server)</li>
%%  <li>`{max_line_lenght, Max}': set the maximum size of a line parsed
%%  before we give up.</li>
%%  <li>`{max_lines_empty, Max}': the maximum number of empty line we
%%  accept before the first line happen</li>
%%  <li>`{max_header_size, Bytes}': the maximum size of the header section,
%%  trailers included (default 1 MiB, or `infinity'). Past it the parser
%%  returns `{error, headers_too_large}'.</li>
%%  <li>`{max_headers, Count}': the maximum number of header fields,
%%  trailers included (default 1000, or `infinity'). Past it the parser
%%  returns `{error, too_many_headers}'.</li>
%% </ul>
-spec parser(parser_options()) -> parser().
parser(Options) ->
  parse_options(Options, #hparser{}).

%% @doc retrieve a parser property.
%% Properties are:
%% <ul>
%%  <li>`buffer': internal buffer of the parser (non parsed)</li>
%%  <li>`state': the current state (on_status, on_header, on_body, done)</li>
%%  <li>`version': HTTP version</li>
%%  <li>`content_length': content length header if any</li>
%%  <li>`transfer_encoding': transfer encoding header if any</li>
%%  <li>`body_framing': once the body is being read, how it ends: `chunked',
%%  `length' (Content-Length) or `close' (when the server closes)</li>
%%  <li>`content_type': content type header if any</li>
%%  <li>`location': location header if any</li>
%%  <li>`connection': connection header if any.</li>
%% </ul>
-spec get(parser(), atom() | [atom()]) -> any().
get(Parser, Props) when is_list(Props) ->
  [get_property(P, Parser) || P <- Props];
get(Parser, Prop) ->
  get_property(Prop, Parser).

%% @doc Execute the parser with the current buffer.
-spec execute(#hparser{}) -> parser_result().
execute(St) ->
  execute(St, <<>>).

%% @doc Execute the parser with the new buffer
-spec execute(#hparser{}, binary()) -> parser_result().
execute(#hparser{state=Status, buffer=Buffer}=St, Bin) ->
  %% update the state with the new buffer
  NBuffer = << Buffer/binary, Bin/binary >>,
  St1 = St#hparser{buffer=NBuffer},

  %% process the right state.
  case Status of
    done -> done;
    on_first_line -> parse_first_line(NBuffer, St1, 0);
    on_header -> parse_headers(St1);
    on_body -> parse_body(St1);
    on_trailers -> parse_trailers(St1);
    on_junk -> skip_junks(St1)
  end.

%% Empty lines must be using \r\n.
parse_first_line(<< $\n, Buffer/binary >>, #hparser{empty_lines = Empty0} = St, Empty) ->
  parse_first_line(Buffer, St#hparser{buffer = Buffer, empty_lines = Empty0 + 1}, Empty + 1);
%% We limit the length of the first-line to MaxLength to avoid endlessly
%% reading from the socket and eventually crashing.
parse_first_line(_Buffer, #hparser{max_empty_lines=MaxEmpty}, Empty) when Empty >= MaxEmpty ->
  {error, bad_request};
parse_first_line(Buffer, St=#hparser{type=Type,
  max_line_length=MaxLength,
  max_empty_lines=MaxEmpty}, Empty) ->
  case match_eol(Buffer, 0) of
    nomatch when byte_size(Buffer) > MaxLength ->
      {error, line_too_long};
    nomatch ->
      {more, St#hparser{empty_lines=Empty}};
    1 when Empty =:= MaxEmpty ->
      {error, bad_request};
    1 ->
      << _:16, Rest/binary >> = Buffer,
      parse_first_line(Rest, St#hparser{buffer=Rest}, Empty + 1);
    _ when Type =:= auto ->
      case parse_request_line(St) of
        {request, _Method, _URI, _Version, _NState} = Req -> Req;
        {error, bad_request} -> parse_response_line(St)
      end;
    _ when Type =:= response ->
      case parse_response_line(St) of
	  {error, bad_request} -> {error, bad_request};
	  %% Return all responses including 1xx informational (issue #631)
	  {response, Version, StatusInt, Reason, NState} ->
	      {response, Version, StatusInt, Reason, NState}
      end;
    _ when Type =:= request ->
      parse_request_line(St)
  end.

match_eol(<< $\n, _/bits >>, N) ->
  N;
match_eol(<< _, Rest/bits >>, N) ->
  match_eol(Rest, N + 1);
match_eol(_, _) ->
  nomatch.

%% @doc parse status
parse_response_line(#hparser{}=St) ->
  parse_response_line([<<"\r\n">>, <<"\n">>], St).

parse_response_line([], _St) ->
  {error, bad_request};
parse_response_line([Sep | SepRest], #hparser{buffer=Buf}=St) ->
  case binary:split(Buf, Sep) of
    [Line, Rest] ->
      parse_response_version(Line, St#hparser{buffer=Rest});
    _Other ->
      parse_response_line(SepRest, #hparser{buffer=Buf}=St)
  end.


parse_response_version(<< "HTTP/", High, ".", Low, $\s, Rest/binary >>, St)
  when High >= $0, High =< $9, Low >= $0, Low =< $9 ->
  Version = { High -$0, Low - $0},
  parse_status(Rest, St, Version, <<>>);
parse_response_version(_, _) ->
  {error, bad_request}.

parse_status(<<>>, St, Version, Acc) ->
  parse_reason(<<>>, St, Version, Acc);
parse_status(<< C, Rest/bits >>, St, Version, Acc) ->
  case C of
    $\r ->  {error, bad_request};
    $\s -> parse_reason(Rest, St, Version, Acc);
    _ -> parse_status(Rest, St, Version, << Acc/binary, C >>)
  end.

parse_reason(Reason, St, Version, StatusCode) ->
  %% Handle non-standard decimal status codes (e.g., 401.1 from IIS) by truncating
  StatusCodeInt = case binary:split(StatusCode, <<".">>) of
    [IntPart, _DecPart] -> IntPart;
    [IntPart] -> IntPart
  end,
  %% RFC 9112 section 4: status-code = 3DIGIT. Anything else is a malformed
  %% status line, reported like the other ones instead of raising.
  case StatusCodeInt of
    << A, B, C >> when A >= $0, A =< $9, B >= $0, B =< $9, C >= $0, C =< $9 ->
      StatusInt = (A - $0) * 100 + (B - $0) * 10 + (C - $0),
      NState = St#hparser{type=response,
        version=Version,
        state=on_header,
        partial_headers=[]},
      {response, Version, StatusInt, Reason, NState};
    _ ->
      {error, bad_request}
  end.


parse_request_line(#hparser{buffer=Buf}=St) ->
  parse_method(Buf, St, <<>>).

parse_method(<< C, Rest/bits >>, St, Acc) ->
  case C of
    $\r ->  {error, bad_request};
    $\n ->  {error, bad_request};
    $\s -> parse_uri(Rest, St, Acc);
    _ -> parse_method(Rest, St, << Acc/binary, C >>)
  end.

parse_uri(<< $\r, _/bits >>, _St, _) ->
  {error, bad_request};
parse_uri(<< "* ", Rest/bits >>, St, Method) ->
  parse_version(Rest, St, Method, <<"*">>);
parse_uri(Buffer, St, Method) ->
  parse_uri_path(Buffer, St, Method, <<>>).

parse_uri_path(<< C, Rest/bits >>, St, Method, Acc) ->
  case C of
    $\r -> {error, bad_request};
    $\n -> {error, bad_request};
    $\s -> parse_version(Rest, St, Method, Acc);
    _ -> parse_uri_path(Rest, St, Method, << Acc/binary, C >>)
  end.

parse_version(<< "HTTP/", High, ".", Low, Rest0/binary >>, St, Method, URI)
  when High >= $0, High =< $9, Low >= $0, Low =< $9 ->
  Version = { High -$0, Low - $0},
  case Rest0 of
    <<"\r\n", Rest/binary>> ->
      request_line(Method, URI, Version, St#hparser{buffer=Rest});
    <<"\n", Rest/binary>> ->
      request_line(Method, URI, Version, St#hparser{buffer=Rest});
    _ ->
      {error, bad_request}
  end;
parse_version(_, _, _, _) ->
  {error, bad_request}.

request_line(Method, URI, Version, St) ->
  NState = St#hparser{type=request,
    version=Version,
    method=Method,
    state=on_header,
    partial_headers=[]},
  {request, Method, URI, Version, NState}.

%% @doc fetch all headers
parse_headers(#hparser{}=St) ->
  parse_header(St).


parse_header(#hparser{buffer=Buf, scan_from=From}=St) ->
  %% Until a line ends, only scan the bytes that arrived since the last
  %% call: rescanning the whole buffer on every read is quadratic in the
  %% length of a header line.
  Size = byte_size(Buf),
  case binary:match(Buf, <<"\n">>, [{scope, {From, Size - From}}]) of
    nomatch ->
      header_more(St#hparser{scan_from=Size});
    _ ->
      parse_header_sep([<<"\r\n">>, <<"\n">>], St#hparser{scan_from=0})
  end.

%% A header line is still incomplete: wait for more, within max_header_size.
header_more(#hparser{buffer=Buf, header_size=HSize, max_header_size=Max}=St) ->
  case HSize + byte_size(Buf) > Max of
    true -> {error, headers_too_large};
    false -> {more, St}
  end.

parse_header_sep([], St) ->
  {more, St};
parse_header_sep([Sep | SepRest], #hparser{buffer=Buf}=St) ->
  case binary:split(Buf, Sep) of
    [_, _] ->
      parse_header_(Sep, St);
    [Buf] ->
      parse_header_sep(SepRest, St)
  end.

parse_header_(Sep, #hparser{buffer=Buf}=St) ->
  case binary:split(Buf, Sep) of
    [<<>>, Rest] ->
      {headers_complete, St#hparser{buffer=Rest,
        state=on_body}};
    [Line, << " ", Rest/binary >> ] ->
      NewBuf = iolist_to_binary([Line, " ", Rest]),
      parse_header_(Sep, St#hparser{buffer=NewBuf});
    [Line, << "\t", Rest/binary >> ] ->
      NewBuf = iolist_to_binary([Line, " ", Rest]),
      parse_header_(Sep, St#hparser{buffer=NewBuf});
    [Line, Rest]->
      parse_header(Line, St#hparser{buffer=Rest});
    [Buf] ->
      {more, St}
  end.

parse_header(Line, #hparser{header_size=HSize, header_count=Count,
                             max_header_size=MaxSize, max_headers=MaxCount}=St) ->
  HSize1 = HSize + byte_size(Line) + 2,
  Count1 = Count + 1,
  if
    HSize1 > MaxSize ->
      {error, headers_too_large};
    Count1 > MaxCount ->
      {error, too_many_headers};
    true ->
      case binary:split(Line, <<":">>) of
        [_NoColon] ->
          %% RFC 9112 section 5: field-line = field-name ":" OWS field-value
          %% OWS. A line without a colon is not a field line (curl refuses
          %% it too, "Header without colon").
          {error, invalid_header};
        [Key, V] ->
          Value = hackney_bstr:trim(V),
          warn_framing_name(Key),
          St1 = update_parser_header(Key, Value,
                                     St#hparser{header_size=HSize1, header_count=Count1}),
          {header, {Key, Value}, St1}
      end
  end.

%% RFC 9112 section 5.1 allows no whitespace between a field name and its
%% colon. Such a field keeps being read as an unknown field (as curl does),
%% but when it would have been Transfer-Encoding or Content-Length, a proxy
%% that removes the whitespace frames the message differently: say so.
warn_framing_name(Key) ->
  case byte_size(Key) > 0 andalso binary:last(Key) of
    C when C =:= $\s; C =:= $\t ->
      case hackney_bstr:to_lower(string:trim(Key, trailing, " \t")) of
        Name when Name =:= <<"transfer-encoding">>; Name =:= <<"content-length">> ->
          logger:warning("hackney: ignored a ~s response field with whitespace "
                         "before its colon", [Name], #{domain => [hackney]});
        _ ->
          ok
      end;
    _ ->
      ok
  end.

%% Fast path for common headers using case-insensitive pattern matching
%% This avoids calling to_lower/trim for every header
update_parser_header(Key, Value, St) ->
  case byte_size(Key) of
    14 -> maybe_content_length(Key, Value, St);
    17 -> maybe_transfer_encoding(Key, Value, St);
    10 -> maybe_connection(Key, Value, St);
    12 -> maybe_content_type(Key, Value, St);
    8 -> maybe_location(Key, Value, St);
    16 -> maybe_content_encoding(Key, Value, St);
    _ -> St
  end.

maybe_content_length(Key, Value, St=#hparser{clen=Prev}) ->
  case hackney_bstr:to_lower(Key) of
    <<"content-length">> ->
      St#hparser{clen=merge_content_length(Prev, field_content_length(Value))};
    _ -> St
  end.

%% RFC 9112 section 6.3 item 5: a Content-Length that is not 1*DIGIT is
%% invalid framing. A comma-separated list whose values are all valid and
%% equal is read as that single value (RFC 9110 section 8.6), and so are
%% several fields carrying the same value. Anything else is `bad_int'.
field_content_length(Value) ->
  case lists:usort([parse_content_length(V)
                    || V <- binary:split(Value, <<",">>, [global])]) of
    [{ok, Len}] -> Len;
    _ -> bad_int
  end.

merge_content_length(undefined, New) -> New;
merge_content_length(Len, Len) -> Len;
merge_content_length(_, _) -> bad_int.

%% @doc Parse one Content-Length value: 1*DIGIT (RFC 9110 section 8.6),
%% surrounding whitespace ignored. A sign, an empty value or more digits than
%% any real length needs is refused.
-spec parse_content_length(iodata()) -> {ok, non_neg_integer()} | error.
parse_content_length(Value) ->
  Bin = string:trim(iolist_to_binary(Value)),
  case byte_size(Bin) of
    N when N > 0, N =< ?MAX_CONTENT_LENGTH_DIGITS ->
      case lists:all(fun(C) -> C >= $0 andalso C =< $9 end, binary_to_list(Bin)) of
        true -> {ok, binary_to_integer(Bin)};
        false -> error
      end;
    _ ->
      error
  end.

%% Several Transfer-Encoding fields form one list of codings, in order
%% (RFC 9110 section 5.3).
maybe_transfer_encoding(Key, Value, St=#hparser{te=Prev}) ->
  case hackney_bstr:to_lower(Key) of
    <<"transfer-encoding">> ->
      TE = hackney_bstr:to_lower(Value),
      St#hparser{te = case Prev of
                        <<>> -> TE;
                        _ -> <<Prev/binary, ", ", TE/binary>>
                      end};
    _ -> St
  end.

%% RFC 9112 section 6.3 item 4: the body is chunked when chunked is the
%% final transfer coding. chunked applied twice is invalid (section 6.1). A
%% response whose last coding is something else runs until the server
%% closes; a request cannot be framed. Only the chunked framing is removed:
%% other transfer codings are left on the body.
te_framing(<<>>) ->
  none;
te_framing(TE) ->
  Codings = [C || C <- [hackney_bstr:trim(C0) || C0 <- binary:split(TE, <<",">>, [global])],
                  C =/= <<>>],
  case [C || C <- Codings, C =:= <<"chunked">>] of
    _ when Codings =:= [] -> none;
    [_, _ | _] -> invalid;
    _ -> case lists:last(Codings) of
           <<"chunked">> -> chunked;
           _ -> not_chunked
         end
  end.

maybe_connection(Key, Value, St) ->
  case hackney_bstr:to_lower(Key) of
    <<"connection">> ->
      St#hparser{connection=hackney_bstr:to_lower(Value)};
    _ -> St
  end.

maybe_content_type(Key, Value, St) ->
  case hackney_bstr:to_lower(Key) of
    <<"content-type">> ->
      St#hparser{ctype=hackney_bstr:to_lower(Value)};
    _ -> St
  end.

maybe_location(Key, Value, St) ->
  case hackney_bstr:to_lower(Key) of
    <<"location">> ->
      St#hparser{location=Value};
    _ -> St
  end.

maybe_content_encoding(Key, Value, St) ->
  case hackney_bstr:to_lower(Key) of
    <<"content-encoding">> ->
      St#hparser{content_encoding=hackney_bstr:to_lower(Value)};
    _ -> St
  end.


skip_junks(#hparser{buffer=Buf}=St) ->
  case binary:split(Buf, <<"\r\n">>) of
    [<<>>, Rest] ->
      {more, St#hparser{buffer=Rest, state=on_first_line}};
    [_Line, Rest]->
      skip_junks(St#hparser{buffer=Rest});
    [Buf] ->
      {more, St}
  end.

parse_trailers(St) ->
  case parse_trailers(St, []) of
    {ok, _Trailers, #hparser{buffer=Rest1}} ->
      {done, Rest1};
    {more, St2} ->
      {more, St2};
    {error, _} = Error ->
      Error
  end.

parse_trailers(St, Acc) ->
  case parse_headers(St) of
    {header, Header, St2} -> parse_trailers(St2, [Header | Acc]);
    {headers_complete, St2} -> {ok, lists:reverse(Acc), St2};
    {more, St2} -> {more, St2};
    {error, _} = Error -> Error
  end.

parse_body(#hparser{body_state=waiting, method= <<"HEAD">>, buffer=Buffer}) ->
 {done, Buffer};
parse_body(St=#hparser{body_state=waiting, type=response, version={1, 0}, te=TE})
  when TE =/= <<>> ->
  %% RFC 9112 section 6.1: an HTTP/1.0 message with Transfer-Encoding has
  %% faulty framing, even with a Content-Length. Read the body until the
  %% server closes; hackney_keepalive closes the connection after it.
  parse_body(St#hparser{body_state=
    {stream, fun te_identity/2, {0, undefined}, fun ce_identity/1}});
parse_body(St=#hparser{body_state=waiting, te=TE, clen=Length, buffer=Buffer,
                       type=Type}) ->
  case {te_framing(TE), Length} of
    {chunked, _} ->
      parse_body(St#hparser{body_state=
      {stream, fun te_chunked/2, {0, 0}, fun ce_identity/1}});
    {invalid, _} ->
      {error, invalid_transfer_encoding};
    {not_chunked, _} when Type =:= request ->
      {error, invalid_transfer_encoding};
    {not_chunked, _} ->
      parse_body(St#hparser{body_state=
        {stream, fun te_identity/2, {0, undefined}, fun ce_identity/1}});
    {_, 0} ->
      {done, Buffer};
    {_, bad_int} ->
      %% RFC 9112 section 6.3 item 5: unrecoverable, the response is
      %% discarded and the connection closed.
      {error, invalid_content_length};
    {_, _} ->
      parse_body(
        St#hparser{body_state={stream, fun te_identity/2, {0, Length}, fun ce_identity/1}}
       )
  end;
parse_body(#hparser{body_state=done, buffer=Buffer}) ->
  {done, Buffer};
parse_body(St=#hparser{buffer=Buffer, body_state={stream, _, _, _}}) when byte_size(Buffer) > 0 ->
  transfer_decode(Buffer, St#hparser{buffer= <<>>});
parse_body(St) ->
  {more, St, <<>>}.


-spec transfer_decode(binary(), #hparser{})
    -> {ok, binary(), #hparser{}} | {done, binary()} | {error, atom()}.
transfer_decode(Data, St=#hparser{
  body_state={stream, TransferDecode,
    TransferState, ContentDecode},
  buffer=Buf}) ->
  case TransferDecode(Data, TransferState) of
    {ok, Data2, TransferState2} ->
      content_decode(ContentDecode, Data2,
        St#hparser{body_state= {stream,
          TransferDecode,
          TransferState2,
          ContentDecode}});
    {ok, Data2, Rest, TransferState2} ->
      content_decode(ContentDecode, Data2,
        St#hparser{buffer=Rest,
          body_state={stream,
            TransferDecode,
            TransferState2,
            ContentDecode}});
    {chunk_done, Rest} ->
      parse_trailers(St#hparser{buffer=Rest, state=on_trailers, body_state=done});
    {chunk_ok, Chunk, Rest} ->
      {ok, Chunk, St#hparser{buffer=Rest,
        body_state={stream, TransferDecode, {0, 0}, ContentDecode}}};
    {chunk_part, Part, TransferState2, Rest} ->
      {ok, Part, St#hparser{buffer=Rest,
        body_state={stream, TransferDecode, TransferState2, ContentDecode}}};
    more ->
      {more, St#hparser{buffer=Data}, Buf};
    {more, TransferState2, Rest} ->
      {more, St#hparser{buffer=Rest, body_state={stream, TransferDecode, TransferState2, ContentDecode}}, Buf};
    {done, Rest} ->
      {done, Rest};
    {done, Data2, _Rest} ->
      content_decode(ContentDecode, Data2,
        St#hparser{body_state=done});
    {done, Data2, _Length, Rest} ->
      content_decode(ContentDecode, Data2, St#hparser{buffer=Rest,
        body_state=done});
    done ->
      {done, <<>>};
    {error, Reason} ->
      {error, Reason}
  end.


-spec content_decode(fun(), binary(), #hparser{})
    -> {ok, binary(), #hparser{}} | {error, atom()}.
content_decode(ContentDecode, Data, St) ->
  case ContentDecode(Data) of
    {ok, Data2} -> {ok, Data2, St};
    {error, Reason} -> {error, Reason}
  end.


%% @doc Decode a stream of chunks.
%%
%% Chunk data is handed out as it arrives rather than once the whole chunk
%% is buffered, so memory stays bounded by one read and a body cap such as
%% max_body_size is checked as the body grows: a peer declaring one huge
%% chunk can no longer make us buffer all of it. `{remaining, R}' means R
%% data bytes of the current chunk are still to come, then its CRLF; any
%% other state is at a chunk-size line.
-spec te_chunked(binary(), any())
    -> done
  | {chunk_done, binary()}
  | {chunk_ok, binary(), binary()}
  | {chunk_part, binary(), {remaining, non_neg_integer()}, binary()}
  | more
  | {more, {remaining, non_neg_integer()} | {0, 0}, binary()}
  | {error, invalid_chunk_size | poorly_formatted_chunked_size}.
te_chunked(Data, {remaining, R}) ->
  te_chunk_data(Data, R);
te_chunked(<<>>, _) ->
  done;
te_chunked(Data, _) ->
  case read_size(Data) of
    {ok, 0, Rest} ->
      {chunk_done, Rest};
    {ok, Size, <<>>} ->
      {more, {remaining, Size}, <<>>};
    {ok, Size, Rest} ->
      te_chunk_data(Rest, Size);
    eof when byte_size(Data) > ?MAX_CHUNK_LINE ->
      %% RFC 9112 7.1 puts no bound on the size line or its extensions; we
      %% do, so an endless line is not buffered (and rescanned) forever.
      {error, invalid_chunk_size};
    eof ->
      more;
    {error, _} = Error ->
      Error
  end.

%% R data bytes of the current chunk are still to come, then its CRLF.
te_chunk_data(Data, R) when byte_size(Data) >= R + 2 ->
  case Data of
    <<Chunk:R/binary, "\r\n", Rest/binary>> when R > 0 ->
      {chunk_ok, Chunk, Rest};
    <<"\r\n">> ->
      %% The chunk ended with the last read: wait for the next size line.
      {more, {0, 0}, <<>>};
    <<"\r\n", Rest/binary>> ->
      te_chunked(Rest, {0, 0});
    _ ->
      {error, poorly_formatted_chunked_size}
  end;
te_chunk_data(Data, R) when byte_size(Data) =:= R + 1 ->
  %% All the data and the first byte of the CRLF.
  case Data of
    <<Chunk:R/binary, "\r">> when R > 0 -> {chunk_part, Chunk, {remaining, 0}, <<"\r">>};
    <<"\r">> -> {more, {remaining, 0}, <<"\r">>};
    _ -> {error, poorly_formatted_chunked_size}
  end;
te_chunk_data(<<>>, R) ->
  {more, {remaining, R}, <<>>};
te_chunk_data(Data, R) ->
  {chunk_part, Data, {remaining, R - byte_size(Data)}, <<>>}.

%% @doc Decode an identity stream.
-spec te_identity(binary(), {non_neg_integer(), non_neg_integer()})
    -> {ok, binary(), {non_neg_integer(), non_neg_integer()}}
  | {done, binary(), non_neg_integer(), binary()}.
te_identity(Data, {Streamed, Total})
  when (Streamed + byte_size(Data)) < Total ->
  {ok, Data, {Streamed + byte_size(Data), Total}};
te_identity(Data, {Streamed, Total}) ->
  Size = Total - Streamed,
  << Data2:Size/binary, Rest/binary >> = Data,
  {done, Data2, Total, Rest}.

%% @doc Decode an identity content.
-spec ce_identity(binary()) -> {ok, binary()}.
ce_identity(Data) ->
  {ok, Data}.

read_size(Data) ->
  read_size(Data, 0, 0).

read_size(<<>>, _, _) ->
  eof;
%% The size line's CRLF terminator is split across two reads and the buffer
%% ends on the lone \r: wait for the \n instead of treating the line as
%% malformed (issue #901).
read_size(<<"\r">>, _, _) ->
  eof;

read_size(<<"\r\n", Rest/binary>>, Size, Len) when Len > 0 ->
  {ok, Size, Rest};
read_size(<<"\r\n", _Rest/binary>>, _, 0) ->
  eof;

read_size(<<"\n", Rest/binary>>, Size, Len) when Len > 0 ->
  {ok, Size, Rest};
read_size(<<"\n", _Rest/binary>>, _, 0) ->
  eof;

%% RFC 9112 section 7.1: chunk-size [ chunk-ext ] CRLF, where chunk-ext
%% starts with optional whitespace then ";". Skip the extensions; whitespace
%% followed by anything else is not a chunk-size line.
read_size(<<$;, Rest/binary>>, Size, Len) when Len > 0 ->
  skip_to_eol(Rest, Size, Len);
read_size(<<C, Rest/binary>>, Size, Len) when (C =:= $\s orelse C =:= $\t), Len > 0 ->
  read_size_bws(Rest, Size, Len);

%% Parse hex digits directly
read_size(<<C, Rest/binary>>, Size, Len) when C >= $0, C =< $9, Len < ?MAX_CHUNK_SIZE_DIGITS ->
  read_size(Rest, (Size bsl 4) bor (C - $0), Len + 1);
read_size(<<C, Rest/binary>>, Size, Len) when C >= $a, C =< $f, Len < ?MAX_CHUNK_SIZE_DIGITS ->
  read_size(Rest, (Size bsl 4) bor (C - $a + 10), Len + 1);
read_size(<<C, Rest/binary>>, Size, Len) when C >= $A, C =< $F, Len < ?MAX_CHUNK_SIZE_DIGITS ->
  read_size(Rest, (Size bsl 4) bor (C - $A + 10), Len + 1);

read_size(_, _, _) ->
  {error, invalid_chunk_size}.

%% Whitespace after the chunk size: only more whitespace, a chunk extension
%% or the end of the line may follow ("5 9" or "0 junk" is not a size line).
read_size_bws(<<C, Rest/binary>>, Size, Len) when C =:= $\s; C =:= $\t ->
  read_size_bws(Rest, Size, Len);
read_size_bws(<<$;, Rest/binary>>, Size, Len) ->
  skip_to_eol(Rest, Size, Len);
read_size_bws(<<"\r\n", Rest/binary>>, Size, _Len) ->
  {ok, Size, Rest};
read_size_bws(<<"\n", Rest/binary>>, Size, _Len) ->
  {ok, Size, Rest};
read_size_bws(<<>>, _, _) ->
  eof;
read_size_bws(<<"\r">>, _, _) ->
  eof;
read_size_bws(_, _, _) ->
  {error, invalid_chunk_size}.

%% Skip characters until end of line
skip_to_eol(<<"\r\n", Rest/binary>>, Size, Len) when Len > 0 ->
  {ok, Size, Rest};
skip_to_eol(<<"\n", Rest/binary>>, Size, Len) when Len > 0 ->
  {ok, Size, Rest};
skip_to_eol(<<_, Rest/binary>>, Size, Len) ->
  skip_to_eol(Rest, Size, Len);
skip_to_eol(<<>>, _, _) ->
  eof.

%% @private

parse_options([], St) ->
  St;
parse_options([auto | Rest], St) ->
  parse_options(Rest, St#hparser{type=auto});
parse_options([request | Rest], St) ->
  parse_options(Rest, St#hparser{type=request});
parse_options([response | Rest], St) ->
  parse_options(Rest, St#hparser{type=response});
parse_options([{max_line_length, MaxLength} | Rest], St) ->
  parse_options(Rest, St#hparser{max_line_length=MaxLength});
parse_options([{max_empty_lines, MaxEmptyLines} | Rest], St) ->
  parse_options(Rest, St#hparser{max_empty_lines=MaxEmptyLines});
parse_options([{max_header_size, Max} | Rest], St) ->
  parse_options(Rest, St#hparser{max_header_size=Max});
parse_options([{max_headers, Max} | Rest], St) ->
  parse_options(Rest, St#hparser{max_headers=Max});
parse_options([_ | Rest], St) ->
  parse_options(Rest, St).

get_property(buffer, #hparser{buffer=Buffer}) ->
  Buffer;
get_property(state, #hparser{state=State}) ->
  State;
get_property(version, #hparser{version=Version}) ->
  Version;
get_property(method, #hparser{method=Method}) ->
  Method;
get_property(transfer_encoding, #hparser{te=TE}) ->
  TE;
get_property(content_length, #hparser{clen=CLen}) ->
  CLen;
get_property(body_framing, #hparser{body_state={stream, Decode, State, _}}) ->
  TeChunked = fun te_chunked/2,
  case {Decode, State} of
    {TeChunked, _} -> chunked;
    {_, {_, undefined}} -> close;
    {_, {_, Total}} when is_integer(Total) -> length;
    _ -> undefined
  end;
get_property(body_framing, _St) ->
  undefined;
get_property(connection, #hparser{connection=Connection}) ->
  Connection;
get_property(content_type, #hparser{ctype=CType}) ->
  CType;
get_property(location, #hparser{location=Location}) ->
  Location.

%%% Private Tests
-ifdef(TEST).

-include_lib("eunit/include/eunit.hrl").

parse_response_header_with_trailing_whitespace_test() ->
  Response = <<"Content-Length: 27515  ">>,
  Parser1 = parser([response]),
  {header, {<<"Content-Length">>, Length}, _} = parse_header(Response, Parser1),
  ?assertEqual(<<"27515">>, Length).

-endif.
