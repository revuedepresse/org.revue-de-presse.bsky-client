:- module(fetch_within, [
    fetch_page/3,
    fetch_page/4,
    fetch_page_destination/3,
    fetch_with_retry/5,
    fetch_with_retry_destination/5,
    fetch_within/3,
    fetch_within_destination/3,
    supported_method/1
]).

/**
A feed request that cannot outlast its deadline.

`http_open/3` takes no timeout: neither the connect, nor the wait for
the response headers, nor the body read is bounded, and the stream it
yields is read to EOF with no deadline either. A peer that accepts a
connection and then says nothing leaves the run blocked for as long as
the peer holds it open, which the watchdog reads as a stalled run.

The fetch is therefore handed to `curl`, whose `--max-time` bounds the
whole exchange, and whose exit status says plainly which way it ended.

The URL and the headers go in a config file rather than on the command
line: one header carries a bearer token, and a command line is readable
by every account on the machine.
*/

:- use_module(library(charsio)).
:- use_module(library(files)).
:- use_module(library(format)).
:- use_module(library(iso_ext)).
:- use_module(library(lists)).

:- use_module('../../os_ext', [
    remove_temporary_file/1,
    shell_or_throw/3,
    temporary_file/2
]).
:- use_module('../../logger', [
    log_error/1
]).
:- use_module('../../stream', [
    read_stream/2
]).

%% fetch_within(+Seconds, +Request, -Response)
%
% `Response` is `response(StatusCode, BodyChars)` when the exchange
% completed within `Seconds`.
%
% Throws `request_timed_out(Seconds)` when it did not, and
% `request_failed(curl_exit(Status))` for any other refusal. Both say
% which run gave up and why, where an unbounded wait says nothing at
% all.
fetch_within(Seconds, Request, response(StatusCode, BodyChars)) :-
    fetch_within_destination(Seconds, Request, response(StatusCode, _Landed, BodyChars)).

%% fetch_within_destination(+Seconds, +Request, -Response)
%
% `Response` is `response(StatusCode, LandedUrl, BodyChars)`:
% `LandedUrl` is the address the redirect chain ended at, which a caller
% following a redirector needs even when the destination then refuses
% it. Everything else is fetch_within/3.
fetch_within_destination(Seconds, request(Method, Endpoint, RequestHeaders), Response) :-
    once(endpoint_quotable(Endpoint)),
    temporary_file("fetch-config", ConfigPath),
    temporary_file("fetch-body", BodyPath),
    temporary_file("fetch-status", StatusPath),
    temporary_file("fetch-data", DataPath),
    % The files go whichever way the fetch goes. A refused one throws,
    % and a throw that skipped the cleanup would leave three files per
    % refusal in a directory nothing else prunes.
    setup_call_cleanup(
        once(write_curl_config(ConfigPath, Seconds, Method, Endpoint, RequestHeaders,
                               BodyPath, DataPath)),
        once(curl_answer(ConfigPath, StatusPath, Seconds, BodyPath, Response)),
        once(discard_fetch_files([ConfigPath, BodyPath, StatusPath, DataPath]))
    ).

curl_answer(ConfigPath, StatusPath, Seconds, BodyPath, Response) :-
    % -q first, so a .curlrc in the account's home cannot add an option
    % to a request this predicate is supposed to describe completely.
    append(["curl -q --config '", ConfigPath, "' > '", StatusPath, "'"], Command),
    shell_or_throw(Command, 'fetching a page', Status),
    once(fetched_or_throw(Status, Seconds, BodyPath, StatusPath, Response)).

% A config directive is one quoted line, so a URL carrying a quote or a
% backslash could write a directive of its own. No endpoint of this
% client has either; one that did would be a caller's bug, said out loud
% rather than sent.
endpoint_quotable(Endpoint) :-
    \+ member('"', Endpoint),
    \+ member('\\', Endpoint).
endpoint_quotable(Endpoint) :-
    once(( member('"', Endpoint) ; member('\\', Endpoint) )),
    throw(unquotable_endpoint(Endpoint)).

% curl's own config format. Every value is quoted, so an `&` in a
% cursor is a character and not a shell operator.
write_curl_config(ConfigPath, Seconds, Method, Endpoint, RequestHeaders,
                  BodyPath, DataPath) :-
    number_chars(Seconds, SecondsChars),
    append(["url = \"", Endpoint, "\"\n"], UrlLine),
    append(["max-time = ", SecondsChars, "\n"], MaxTimeLine),
    append(["output = \"", BodyPath, "\"\n"], OutputLine),
    maplist(header_line, RequestHeaders, HeaderLines),
    append(HeaderLines, HeadersText),
    once(method_lines(Method, DataPath, MethodText)),
    % `location`: http_open/3 followed redirects inside its own builtin,
    % so every endpoint here was written against a client that did.
    % curl sends no Authorization header across hosts on a redirect
    % unless asked to, which is why this is `location` and not
    % `location-trusted`.
    append([UrlLine, MaxTimeLine, OutputLine, MethodText,
            "silent\nshow-error\nlocation\nwrite-out = \"%{http_code}\\n%{url_effective}\"\n",
            HeadersText], ConfigText),
    open(ConfigPath, write, ConfigStream, [type(text)]),
    format(ConfigStream, "~s", [ConfigText]),
    close(ConfigStream).

% A body goes in a file of its own, named from the config: it carries
% the credentials a session is asked for, and a quoted config value
% would have to escape every quote of its JSON.
method_lines(get, _DataPath, "").
method_lines(post(Data), DataPath, MethodText) :-
    open(DataPath, write, DataStream, [type(text)]),
    format(DataStream, "~s", [Data]),
    close(DataStream),
    append(["request = \"POST\"\ndata = \"@", DataPath, "\"\n"], MethodText).

% A header reaches here as `'Name'(Value)`, the shape http_open/3 took.
header_line(Header, Line) :-
    Header =.. [NameAtom, ValueAtom],
    atom_chars(NameAtom, Name),
    atom_chars(ValueAtom, Value),
    append(["header = \"", Name, ": ", Value, "\"\n"], Line).

fetched_or_throw(0, _Seconds, BodyPath, StatusPath,
                 response(StatusCode, LandedUrl, BodyChars)) :-
    once(read_file(StatusPath, Written)),
    once(status_and_landing(Written, StatusChars, LandedUrl)),
    number_chars(StatusCode, StatusChars),
    once(read_file(BodyPath, BodyChars)).
% 28 is curl's "operation timed out", the deadline this predicate exists
% to impose.
fetched_or_throw(28, Seconds, _BodyPath, _StatusPath, _Response) :-
    throw(request_timed_out(Seconds)).
fetched_or_throw(Status, _Seconds, _BodyPath, _StatusPath, _Response) :-
    Status =\= 0,
    Status =\= 28,
    throw(request_failed(curl_exit(Status))).

% curl writes the status on the first line and the address the chain
% ended at on the second.
status_and_landing(Written, StatusChars, LandedUrl) :-
    append(StatusChars, ['\n'|LandedUrl], Written).
status_and_landing(Written, Written, []) :-
    \+ append(_, ['\n'|_], Written).

read_file(Path, Chars) :-
    open(Path, read, Stream, [type(text)]),
    read_stream(Stream, Chars).

% A fetch that threw has already lost its files to the caller; one that
% did not must not leave three behind per page.
discard_fetch_files([]).
discard_fetch_files([Path|Paths]) :-
    once(discard_one_fetch_file(Path)),
    discard_fetch_files(Paths).

discard_one_fetch_file(Path) :-
    file_exists(Path),
    remove_temporary_file(Path).
discard_one_fetch_file(Path) :-
    \+ file_exists(Path).

%% fetch_page(+Endpoint, +RequestHeaders, -Response)
%
% What every endpoint of this client asks for: a page, inside a
% deadline, with one retry.
fetch_page(Endpoint, RequestHeaders, Response) :-
    fetch_page(get, Endpoint, RequestHeaders, Response).

%% fetch_page(+Method, +Endpoint, +RequestHeaders, -Response)
%
% `Method` is `get` or `post(BodyChars)`.
fetch_page(Method, Endpoint, RequestHeaders, Response) :-
    request_deadline(Seconds),
    once(fetch_with_retry(Seconds, Method, Endpoint, RequestHeaders, Response)).

%% fetch_page_destination(+Endpoint, +RequestHeaders, -Response)
%
% fetch_page/3, carrying the address the redirect chain ended at.
fetch_page_destination(Endpoint, RequestHeaders, Response) :-
    request_deadline(Seconds),
    once(fetch_with_retry_destination(Seconds, get, Endpoint, RequestHeaders, Response)).

% Twice the deadline, plus the line the retry logs, has to stay inside
% WORKER_IDLE_TIMEOUT: the point is that a request gives up before the
% watchdog gives up on the whole run.
request_deadline(60).

%% fetch_with_retry(+Seconds, +Method, +Endpoint, +RequestHeaders, -Response)
%
% A peer that went quiet once usually answers the next connection. A
% second silence is the caller's to answer: the feed walk stops on it,
% the single-request endpoints report it.
fetch_with_retry(Seconds, Method, Endpoint, RequestHeaders,
                 response(StatusCode, BodyChars)) :-
    fetch_with_retry_destination(Seconds, Method, Endpoint, RequestHeaders,
                                 response(StatusCode, _Landed, BodyChars)).

%% fetch_with_retry_destination(+Seconds, +Method, +Endpoint, +RequestHeaders, -Response)
%
% fetch_with_retry/5, carrying the address the chain ended at.
fetch_with_retry_destination(Seconds, Method, Endpoint, RequestHeaders, Response) :-
    catch(
        fetch_within_destination(Seconds, request(Method, Endpoint, RequestHeaders),
                                 Response),
        request_timed_out(Seconds),
        ( log_error([request_timed_out(after(Seconds), retrying)]),
          fetch_within_destination(Seconds, request(Method, Endpoint, RequestHeaders),
                                   Response) )
    ).

%% supported_method(+Verb)
%
% The endpoint specs drive the verb, and only GET is a fetch this
% client makes. Anything else is a spec change that has to come with
% its own request shape, not a silent GET.
supported_method(get).
supported_method(Verb) :-
    Verb \= get,
    throw(unsupported_method(Verb)).
