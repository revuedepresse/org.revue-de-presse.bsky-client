:- use_module(library(charsio)).
:- use_module(library(format)).
:- use_module(library(lists)).
:- use_module(library(os)).
:- use_module(library(sockets)).
:- use_module(library(time)).

/**
A peer on a loopback socket, for tests that must not touch a network.

Called as `scryer-prolog tests/stubs/http_peer.pl -- <mode> <port-file>`.
The port is the kernel's to choose and is written to `<port-file>` once
the socket is listening, so a caller never guesses a port that is taken
and can read that file as the signal that the peer is up.

The modes:

  * `silent`: accepts the connection and then says nothing, holding it
    open. This is the shape production showed -- a run logged its
    endpoint, never logged a status code, and died at the watchdog's
    idle limit -- and it is why this peer speaks to a raw socket. An
    HTTP server library answers requests; the defect is a peer that does
    not.
  * `answers`: a minimal feed.
  * `redirects`: `/moved` to `/arrived`, which answers a feed.
    http_open/3 followed redirects inside its builtin, so every endpoint
    ported to the bounded client needs that kept.
  * `echoes`: reports back the method and the body it read, which is how
    a POST is shown to still carry its body.
  * `refuses-after-redirect`: `/moved` to `/gone`, which answers `404`.
    The shape a shortener shows when the article it points at will not
    serve a program: the redirect succeeded and the destination refused,
    and only the first of those is a fact about the link.
*/

run :-
    argv([Mode, PortPath]),
    socket_server_open('127.0.0.1':Port, Socket),
    once(announce_port(Port, PortPath)),
    once(serve(Mode, Socket, Port)).

announce_port(Port, PortPath) :-
    number_chars(Port, PortChars),
    open(PortPath, write, Stream, [type(text)]),
    format(Stream, "~s", [PortChars]),
    close(Stream).

% One connection at a time, for as long as the caller leaves the peer
% running: it is killed from outside once the scenario has its answer.
serve(Mode, Socket, Port) :-
    socket_server_accept(Socket, _Client, Stream, [type(text)]),
    once(answer(Mode, Stream, Port)),
    serve(Mode, Socket, Port).

% Nothing is read and nothing is written: the connection is simply held.
% 600 seconds outlives any deadline a test gives a fetch, and the peer
% is killed long before it elapses.
answer("silent", _Stream, _Port) :-
    sleep(600).
answer("answers", Stream, _Port) :-
    once(read_request(Stream, _Method, _Target, _Body)),
    feed_body(Body),
    once(respond(Stream, "200 OK", ["Content-Type: application/json"], Body)).
answer("redirects", Stream, Port) :-
    once(read_request(Stream, _Method, Target, _Body)),
    once(redirect_or_arrive(Target, Port, Stream)).
answer("refuses-after-redirect", Stream, Port) :-
    once(read_request(Stream, _Method, Target, _Body)),
    once(redirect_or_refuse(Target, Port, Stream)).
answer("echoes", Stream, _Port) :-
    once(read_request(Stream, Method, _Target, Body)),
    once(echo_body(Method, Body, Echoed)),
    once(respond(Stream, "200 OK", ["Content-Type: application/json"], Echoed)).

redirect_or_refuse(Target, Port, Stream) :-
    append("/moved", _, Target),
    number_chars(Port, PortChars),
    append(["Location: http://127.0.0.1:", PortChars, "/gone"], Location),
    respond(Stream, "302 Found", [Location], []).
redirect_or_refuse(Target, _Port, Stream) :-
    \+ append("/moved", _, Target),
    respond(Stream, "404 Not Found", ["Content-Type: text/plain"], "gone").

redirect_or_arrive(Target, Port, Stream) :-
    append("/moved", _, Target),
    number_chars(Port, PortChars),
    append(["Location: http://127.0.0.1:", PortChars, "/arrived"], Location),
    respond(Stream, "302 Found", [Location], []).
redirect_or_arrive(Target, _Port, Stream) :-
    \+ append("/moved", _, Target),
    feed_body(Body),
    respond(Stream, "200 OK", ["Content-Type: application/json"], Body).

feed_body("{\"feed\":[]}").

echo_body(Method, Body, Echoed) :-
    once(body_or_null(Body, Shown)),
    append(["{\"verb\":\"", Method, "\",\"body\":", Shown, "}"], Echoed).

body_or_null([], "null").
body_or_null(Body, Body) :-
    Body \== [].

respond(Stream, Status, Headers, Body) :-
    length(Body, Length),
    number_chars(Length, LengthChars),
    maplist(header_line, Headers, HeaderLines),
    append(HeaderLines, HeadersText),
    append(["HTTP/1.1 ", Status, "\r\n", HeadersText,
            "Content-Length: ", LengthChars, "\r\n\r\n", Body], Response),
    format(Stream, "~s", [Response]),
    close(Stream).

header_line(Header, Line) :-
    append([Header, "\r\n"], Line).

%% read_request(+Stream, -Method, -Target, -Body)
%
% Enough of a request to answer it: the method, the target, and the body
% a POST carries. The headers are read to their blank line because a
% client that is still holding the connection open sends no end of file
% to read to, and the body by its declared length for the same reason.
read_request(Stream, Method, Target, Body) :-
    once(read_until_blank_line(Stream, [], Head)),
    once(request_line(Head, Method, Target)),
    once(content_length(Head, Length)),
    once(read_body(Length, Stream, Body)).

read_until_blank_line(Stream, Seen, Head) :-
    get_char(Stream, Char),
    once(head_so_far(Char, Stream, Seen, Head)).

head_so_far(end_of_file, _Stream, Seen, Head) :-
    reverse(Seen, Head).
head_so_far(Char, Stream, Seen, Head) :-
    Char \== end_of_file,
    reverse([Char|Seen], SoFar),
    once(head_done_or_more(SoFar, Char, Stream, Seen, Head)).

head_done_or_more(SoFar, _Char, _Stream, _Seen, SoFar) :-
    append(_, "\r\n\r\n", SoFar).
head_done_or_more(SoFar, Char, Stream, Seen, Head) :-
    \+ append(_, "\r\n\r\n", SoFar),
    read_until_blank_line(Stream, [Char|Seen], Head).

request_line(Head, Method, Target) :-
    append(Line, Rest, Head),
    append("\r\n", _, Rest),
    append(Method, [' '|AfterMethod], Line),
    append(Target, [' '|_Version], AfterMethod).

content_length(Head, Length) :-
    once(declared_length(Head, Length)).

% Header names are matched with the case folded away: curl writes
% `Content-Length`, and the engine's own client -- hyper underneath --
% writes `content-length`. A peer that reads only one of them reports a
% POST as bodiless, which is a defect in the peer and reads as one in
% whatever it was testing.
declared_length(Head, Length) :-
    once(folded(Head, Folded)),
    append(_, Tail, Folded),
    append("content-length: ", AfterName, Tail),
    append(Digits, Rest, AfterName),
    append("\r\n", _, Rest),
    catch(number_chars(Length, Digits), _, false).
declared_length(_Head, 0).

folded(Chars, Folded) :-
    maplist(folded_char, Chars, Folded).

folded_char(Char, Folded) :-
    char_code(Char, Code),
    Code >= 0'A,
    Code =< 0'Z,
    Lowered is Code + 32,
    char_code(Folded, Lowered).
folded_char(Char, Char) :-
    char_code(Char, Code),
    \+ ( Code >= 0'A, Code =< 0'Z ).

read_body(0, _Stream, []).
read_body(Length, Stream, Body) :-
    Length > 0,
    get_n_chars(Stream, Length, Body).

:- initialization(run).
