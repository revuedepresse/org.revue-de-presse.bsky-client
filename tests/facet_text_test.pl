:- module(facet_text_test, [run_test/0]).

:- use_module(library(charsio)).
:- use_module(library(dif)).
:- use_module(library(format)).
:- use_module(library(lists)).

:- use_module('../src/facet_text', [text_with_whole_addresses/3]).
:- use_module('quads', [run_quads/2]).

/*
A post's text carries the address cut short for display; the record's
facets carry the whole one, with the byte range it occupies. Storing the
text alone is what made 18,523 addresses need recovering, and the
collector runs every hour, so the repair only stops being needed once
this holds at ingestion.

Bluesky indexes a facet in UTF-8 *bytes*, not characters, and these are
French-language posts: an accent before the link shifts every byte offset
past it. A character-indexed implementation is right until the first
é and wrong after it, which is why the second case exists.

The third trap is order. Replacing a cut address with a whole one makes
the text longer, so every offset after it moves. Applied left to right,
the second facet in a post lands in the wrong place; applied right to
left, no offset is disturbed before it is used.

Run: scryer-prolog ./tests/facet_text_test.pl -g run_test
*/

link_facet(Start, End, Uri, Facet) :-
    Facet = pairs([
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
    ]).

mention_facet(Start, End, Facet) :-
    Facet = pairs([
        string("features")-list([
            pairs([
                string("$type")-string("app.bsky.richtext.facet#mention"),
                string("did")-string("did:plc:somebody")
            ])
        ]),
        string("index")-pairs([
            string("byteEnd")-number(End),
            string("byteStart")-number(Start)
        ])
    ]).

% Offsets are computed from the text rather than written out, so a fixture
% cannot drift from what it claims to describe.
byte_length(Chars, Length) :-
    chars_utf8bytes(Chars, Bytes),
    length(Bytes, Length).

span(Before, Token, Start, End) :-
    byte_length(Before, Start),
    byte_length(Token, TokenLength),
    End is Start + TokenLength.

whole("https://www.youtube.com/watch?v=X0HYRAfeD6o&t=1234s").
whole2("https://rue89bordeaux.com/2025/11/une-enquete-au-long-cours/").

case(one_link, Text, [Facet], Expected) :-
    Text = "voir www.youtube.com/watch?v=X0HY... pour la suite",
    span("voir ", "www.youtube.com/watch?v=X0HY...", Start, End),
    whole(Uri),
    link_facet(Start, End, Uri, Facet),
    Expected = "voir https://www.youtube.com/watch?v=X0HYRAfeD6o&t=1234s pour la suite".

% An accent before the link: byte offsets and character offsets diverge here.
case(accented_prefix, Text, [Facet], Expected) :-
    Text = "à lire堀 www.youtube.com/watch?v=X0HY... voilà",
    span("à lire堀 ", "www.youtube.com/watch?v=X0HY...", Start, End),
    whole(Uri),
    link_facet(Start, End, Uri, Facet),
    Expected = "à lire堀 https://www.youtube.com/watch?v=X0HYRAfeD6o&t=1234s voilà".

case(no_facets, "voir www.youtube.com/watch?v=X0HY... plus tard", [],
     "voir www.youtube.com/watch?v=X0HY... plus tard").

% A mention carries no uri: there is nothing to put back, and the bytes it
% indexes are a handle, not an address.
case(mention_left_alone, Text, [Facet], Text) :-
    Text = "merci @quelquun pour le lien",
    span("merci ", "@quelquun", Start, End),
    mention_facet(Start, End, Facet).

% Two links: the first replacement lengthens the text, so the second facet's
% offsets only still describe the text if the replacements run right to left.
case(two_links, Text, [First, Second], Expected) :-
    Text = "a www.youtube.com/watch?v=X0HY... b rue89bordeaux.com/2025/11/une-enq... c",
    span("a ", "www.youtube.com/watch?v=X0HY...", Start1, End1),
    span("a www.youtube.com/watch?v=X0HY... b ", "rue89bordeaux.com/2025/11/une-enq...", Start2, End2),
    whole(Uri1),
    whole2(Uri2),
    link_facet(Start1, End1, Uri1, First),
    link_facet(Start2, End2, Uri2, Second),
    Expected = "a https://www.youtube.com/watch?v=X0HYRAfeD6o&t=1234s b https://rue89bordeaux.com/2025/11/une-enquete-au-long-cours/ c".

% The same, handed over in the order a record may carry them.
case(two_links_reversed, Text, [Second, First], Expected) :-
    case(two_links, Text, [First, Second], Expected).

% A facet whose range runs past the end of the text describes a different
% text than the one we hold; leaving it alone is the only safe reading.
case(out_of_range, Text, [Facet], Text) :-
    Text = "court",
    whole(Uri),
    link_facet(2, 400, Uri, Facet).

same_text(A, B) :-
    chars_utf8bytes(A, Bytes),
    chars_utf8bytes(B, Bytes).

% Each case of the table above, asked as its own query.

?- case(one_link, Text, Facets, Expected),
   text_with_whole_addresses(Text, Facets, Got),
   same_text(Got, Expected).
   true.

?- case(accented_prefix, Text, Facets, Expected),
   text_with_whole_addresses(Text, Facets, Got),
   same_text(Got, Expected).
   true.

?- case(no_facets, Text, Facets, Expected),
   text_with_whole_addresses(Text, Facets, Got),
   same_text(Got, Expected).
   true.

?- case(mention_left_alone, Text, Facets, Expected),
   text_with_whole_addresses(Text, Facets, Got),
   same_text(Got, Expected).
   true.

?- case(two_links, Text, Facets, Expected),
   text_with_whole_addresses(Text, Facets, Got),
   same_text(Got, Expected).
   true.

?- case(two_links_reversed, Text, Facets, Expected),
   text_with_whole_addresses(Text, Facets, Got),
   same_text(Got, Expected).
   true.

?- case(out_of_range, Text, Facets, Expected),
   text_with_whole_addresses(Text, Facets, Got),
   same_text(Got, Expected).
   true.

run_test :-
    run_quads("tests/facet_text_test.pl", facet_text_test).

:- initialization(run_test).
