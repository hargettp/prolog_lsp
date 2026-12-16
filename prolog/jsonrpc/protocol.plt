:- begin_tests(protocol).
:- use_module(protocol).
:- use_module(library(http/json)).
:- use_module(library(unix), [pipe/2]).

with_input_from(String, Module:Goal) :-
  setup_and_call_cleanup(
    open_string(String, In),
    setup_and_call_cleanup(
      ( current_input(SaveIn), set_input(In) ),
      Module:Goal, 
      set_input(SaveIn)
      ),
    close(In)
    ).

  test(read_content_length) :-
    with_input_from(
      "Content-Length: 0\r\n",
      jsonrpc_protocol:read_content_length(0)
      ).

  test(read_any_content_type) :-
    with_input_from(
      "Content-Type: something/somehow\r\n",
      jsonrpc_protocol:read_content_type
      ).

  test(read_header1) :-
    with_output_to(
      string(Header),
      (
        format("Content-Length: 0\r\n"),
        format("Content-Type: something/somehow\r\n")
        )
      ),
    with_input_from(
      Header,
      jsonrpc_protocol:read_header(0)
      ).

  test(read_header2) :-
    with_output_to(
      string(Header),
      (
        format("Content-Type: something/somehow\r\n"),
        format("Content-Length: 0\r\n")
        )
      ),
    with_input_from(
      Header,
      jsonrpc_protocol:read_header(0)
      ).

  test(read_header3) :-
    with_output_to(
      string(Header),
      (
        format("Content-Length: 0\r\n")
        )
      ),
    with_input_from(
      Header,
      jsonrpc_protocol:read_header(0)
      ).

  test(read_message) :-
    atom_json_dict(Content, _{ jsonrpc: "2.0", foo: 1 }, []),
    string_length(Content, Size),
    with_output_to(
      string(Payload),
      (
        format("Content-Length: ~w\r\n",[Size]),
        format("\r\n"),
        format("~s",Content)
        )
      ),
    with_input_from(
      Payload,
      jsonrpc_protocol:read_message(_Msg)
      ).

  % read_message succeeds regardless of header order or
  % content-type presence

  test(read_message_content_type_first) :-
    % Content-Type header before Content-Length (reverse order)
    atom_json_dict(Content, _{ jsonrpc: "2.0", method: test2, params: _{b: 2} }, []),
    string_length(Content, Size),
    with_output_to(
      string(Payload),
      (
        format("Content-Type: application/vnd.api+json; charset=utf-8\r\n"),
        format("Content-Length: ~w\r\n", [Size]),
        format("\r\n"),
        format("~s", Content)
        )
      ),
    with_input_from(
      Payload,
      jsonrpc_protocol:read_message(_Msg)
      ).

  test(read_message_no_content_type) :-
    % Content-Type header is optional
    atom_json_dict(Content, _{ jsonrpc: "2.0", method: test3, params: _{c: 3} }, []),
    string_length(Content, Size),
    with_output_to(
      string(Payload),
      (
        format("Content-Length: ~w\r\n", [Size]),
        format("\r\n"),
        format("~s", Content)
        )
      ),
    with_input_from(
      Payload,
      jsonrpc_protocol:read_message(_Msg)
      ).

  % stdin of the language server is a pipe: it cannot seek back past a
  % buffer refill. Place the second header 5 bytes before the 4096-byte
  % buffer boundary so its Content-Length line straddles the refill.
  test(read_message_from_pipe_across_buffer_boundary) :-
    % "Content-Length: 4067\r\n\r\n" is 24 bytes, {"pad":""} is 10
    Pad is 4091 - 24 - 10,
    length(Codes, Pad), maplist(=(0'a), Codes),
    format(string(Body), "{\"pad\":\"~s\"}", [Codes]),
    frame(Body, First),
    assertion(string_length(First, 4091)),
    frame("{\"method\":\"second\"}", Second),
    setup_call_cleanup(
      pipe(In, Out),
      ( format(Out, "~s~s", [First, Second]),
        close(Out),
        read_message(In, _),
        read_message(In, Msg)
        ),
      close(In)
      ),
    Msg.method == "second".

  test(write_read_message) :-
    Msg = _{jsonrpc: "2.0", foo: 1, bar: "baz"},
    with_output_to(
      string(Payload), 
      write_message(Msg)
      ),
    
    with_input_from(
      Payload,
      jsonrpc_protocol:read_message(Msg)
      ).

  test(parse_error) :-
    RawMessage = '{ "jsonrpc" : "2.0", "id" : 1, "method", "echo", "params": [] }',
    % read_message should fail
    \+with_input_from(
      RawMessage,
      jsonrpc_protocol:read_message(_Msg)
      ).

  % Not testing for this at this time
  % test(invalid_request) :-
  %   RawMessage = '{ "id" : 1, "method" : "echo", "params": [] }',
  %   catch(
  %     ( with_input_from(
  %       RawMessage,
  %       jsonrpc_protocol:read_message(Msg)
  %       ), 
  %       format("Message: ~w~n", [Msg]),
  %       fail
  %       ),
  %     error(syntax_error(json(illegal_json)),_),
  %     true
  %     ).

    
frame(Body, Frame) :-
  string_length(Body, Size),
  format(string(Frame), "Content-Length: ~w\r\n\r\n~s", [Size, Body]).

:- end_tests(protocol).
