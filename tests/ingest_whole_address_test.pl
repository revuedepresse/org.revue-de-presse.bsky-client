:- module(ingest_whole_address_test, [run_test/0]).

:- use_module(library(charsio)).
:- use_module(library(format)).
:- use_module(library(lists)).

:- use_module('../src/domain/events/app/bsky/feed/event_getAuthorFeed', [
    insert_record_args/9
]).

/*
What the collector hands the database for a post whose link was cut short.

facet_text_test covers the substitution itself. This covers the wiring: that
the ingest path reads the facets at all, and that the text it passes on to
repository_publication carries the whole address rather than the prefix.

Without this, every hourly run keeps storing prefixes and the recovery pass
has to keep running for ever.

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

% Reported *and* returned: a test that prints [KO] and exits 0 is not a gate,
% which is the shape the neighbouring tests here still have.
report(ok, Label, ok) :-
    format("[ok] ~s~n", [Label]).
report(ko(Detail), Label, ko) :-
    format("[KO] ~s: ~q~n", [Label, Detail]).

outcome_of(true, _, ok).
outcome_of(false, Detail, ko(Detail)).

run_test :-
    post_with_cut_link(CutPost),
    (   text_of(CutPost, CutText)
    ->  (   contains(CutText, "watch?v=X0HYRAfeD6o&t=1234s")
        ->  A = ok ; A = ko(CutText) ),
        (   contains(CutText, "...")
        ->  B = ko(CutText) ; B = ok )
    ;   A = ko('did not decode'), B = ok
    ),
    report(A, "the stored text carries the whole address", RA),
    report(B, "the cut marker is gone", RB),
    post_without_facets(PlainPost),
    (   text_of(PlainPost, PlainText)
    ->  (   contains(PlainText, "rien a signaler")
        ->  C = ok ; C = ko(PlainText) )
    ;   C = ko('did not decode')
    ),
    report(C, "a post with no facets keeps its text", RC),
    (   ( RA == ok, RB == ok, RC == ok )
    ->  format("[OK] ingest_whole_address_test done~n", []),
        halt
    ;   format("[FAILED] ingest_whole_address_test~n", []),
        halt(1)
    ).
