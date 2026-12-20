:- module(ingest_whole_address_test, [run_test/0]).

:- use_module(library(charsio)).
:- use_module(library(format)).
:- use_module(library(lists)).

:- use_module('../src/domain/events/app/bsky/feed/event_getAuthorFeed', [
    insert_record_args/9
]).
:- use_module('quads', [run_quads/2]).

/*
What the collector hands the database for a post whose link was cut short.

facet_text_test covers the substitution itself. This covers the wiring: that
the ingest path reads the facets at all, and that the text it passes on to
repository_publication carries the whole address rather than the prefix.

Without this, every hourly run keeps storing prefixes and the recovery pass
has to keep running for ever.

The quads below are the test: tests/quads.pl reads them back out of
this file. The form this replaces reported each check and collected the
report, because a test that prints [KO] and exits 0 is not a gate; a
rejected quad halts with a status.

Run: scryer-prolog ./tests/ingest_whole_address_test.pl -g run_test
*/

whole("https://www.youtube.com/watch?v=X0HYRAfeD6o&t=1234s").

% "La dérive autoritaire " is 23 bytes: the accent is why this fixture is
% worth having rather than a plain ASCII one.
post_with_cut_link(Post) :-
    Text = "La dérive autoritaire www.youtube.com/watch?v=X0HY...",
    chars_utf8bytes("La dérive autoritaire ", Before),
    length(Before, Start),
    chars_utf8bytes("www.youtube.com/watch?v=X0HY...", Token),
    length(Token, TokenLength),
    End is Start + TokenLength,
    whole(Uri),
    Post = pairs([
        string("post")-pairs([
            string("uri")-string("at://did:plc:probe/app.bsky.feed.post/probe"),
            string("author")-pairs([
                string("did")-string("did:plc:probe"),
                string("handle")-string("probe.bsky.social")
            ]),
            string("likeCount")-number(1),
            string("repostCount")-number(1),
            string("record")-pairs([
                string("text")-string(Text),
                string("createdAt")-string("2026-12-17T17:21:05.586Z"),
                string("facets")-list([
                    pairs([
                        string("features")-list([
                            pairs([
                                string("$type")-string("app.bsky.richtext.facet#link"),
                                string("uri")-string(Uri)
                            ])
                        ]),
                        string("index")-pairs([
                            string("byteEnd")-number(End),
                            string("byteStart")-number(Start)
                        ])
                    ])
                ])
            ])
        ])
    ]).

% A post with no facets at all must still decode: most posts have none, and a
% collector that gave up on them would stop collecting.
post_without_facets(Post) :-
    Post = pairs([
        string("post")-pairs([
            string("uri")-string("at://did:plc:probe/app.bsky.feed.post/plain"),
            string("author")-pairs([
                string("did")-string("did:plc:probe"),
                string("handle")-string("probe.bsky.social")
            ]),
            string("likeCount")-number(0),
            string("repostCount")-number(0),
            string("record")-pairs([
                string("text")-string("rien a signaler"),
                string("createdAt")-string("2026-12-17T17:21:05.586Z")
            ])
        ])
    ]).

text_of(Post, Text) :-
    insert_record_args(Post, _, _, Text, _, _, _, _, _).

contains(Haystack, Needle) :-
    chars_utf8bytes(Haystack, HayBytes),
    chars_utf8bytes(Needle, NeedleBytes),
    append(_, Tail, HayBytes),
    append(NeedleBytes, _, Tail),
    !.

% The stored text carries the whole address, and no longer the prefix
% the post displayed.
?- post_with_cut_link(Post), text_of(Post, Text), contains(Text, "watch?v=X0HYRAfeD6o&t=1234s").
   true.

?- post_with_cut_link(Post), text_of(Post, Text), contains(Text, "...").
   false.

% A post with no facets at all keeps its text: most posts have none, and
% a collector that gave up on them would stop collecting.
?- post_without_facets(Post), text_of(Post, Text), contains(Text, "rien a signaler").
   true.

run_test :-
    run_quads("tests/ingest_whole_address_test.pl", ingest_whole_address_test).

:- initialization(run_test).
