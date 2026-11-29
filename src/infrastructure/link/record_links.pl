:- module(record_links, [
    card_link/2,
    facet_link/2,
    post_record/2,
    record_links/3,
    shortened_record_links/3,
    spine_value/3,
    span_within/3
]).

:- use_module(library(charsio)).
:- use_module(library(dif)).
:- use_module(library(lists)).
:- use_module(library(reif)).

:- use_module('../../link_shortener', [shortened_url_t/2]).

/**
The links a post carries in its record rather than in its text.

`links_of_day_sql/1` finds a day's links by matching `https?://` against
`publication.text`. A post, though, carries its article link in one of
three places and only the first is in the text:

  * typed into the text;
  * hyperlinked by an `app.bsky.richtext.facet#link`, over a phrase or
    over a truncated display stub -- `www.telerama.fr/television/...`,
    which has no scheme, so no linkifier will make it clickable;
  * attached as an `app.bsky.embed.external` card, which the text does
    not mention at all.

So the ledger never learns the other two. This reads them out of
`publication.document`, which holds the feed item as a quoted term: it is
read back with `read_term_from_chars/3` and matched on, rather than
searched as text. A term read is a term; a term scanned for brackets is a
guess about one, and the brackets are inside the post's own prose.

Three things are shaped exactly like a post's own link and must not be
read as one:

  * the author's profile, whose bio carries facets of its own -- reading
    those returns the author's own channel as though it were an article;
  * the author's `app.bsky.graph.verification` record, which carries a
    `uri` pair of the same shape;
  * a quoted post's card, which hangs off `embed`.

spine_value/3 is what keeps them out, and it does so structurally rather
than by ranking candidates: the feed item is a map, and a map's own keys
are reached without ever descending into a value.
*/

%% spine_value(+Key, +Map, -Value)
%
% The value Key has in one of these maps, by walking the map's own
% branches and never descending into a value.
%
% Not descending is the point. A quoted post carries a whole map of its
% own under `embed`, with a `record` key of its own and a card of its
% own; the author carries one under `author`, with facets over a bio. A
% search that went into values would find all of them and have no way
% left to tell them from this post's. The empty map is the atom `t`,
% which matches no clause here, so a key that is absent simply fails.
spine_value(Key, t(Key, Value, _, _, _), Value).
spine_value(Key, t(Other, _, _, Left, _), Value) :-
    dif(Key, Other),
    spine_value(Key, Left, Value).
spine_value(Key, t(Other, _, _, _, Right), Value) :-
    dif(Key, Other),
    spine_value(Key, Right, Value).

%% pair_value(+Key, +Pairs, -Value)
%
% The value a string key has in a `pairs([...])` block. Facets are
% written that way -- `string("uri")-string(...)` -- where the rest of
% the item is written as maps, so both shapes have to be read.
pair_value(Key, pairs(Pairs), Value) :-
    member(string(Key)-Value, Pairs).

%% post_record(+Document, -Record)
%
% The map the post was written as. `read_term_from_chars/3` wants a term
% followed by a period and the column holds no period, so one is added.
post_record(Document, Record) :-
    append(Document, ".", Readable),
    read_term_from_chars(Readable, Item, []),
    spine_value(record, Item, Record).

%% facet_link(+Record, -uri(Uri)-span(Start, End))
%
% Each `#link` facet of the post, with the byte offsets of the text it
% annotates. `index` is a pair of byte offsets into the post's own text,
% which is why span_within/3 counts bytes and not characters: these texts
% are full of multi-byte characters and the two disagree.
facet_link(Record, uri(Uri)-span(Start, End)) :-
    spine_value(facets, Record, Facets),
    member(Facet, Facets),
    pair_value("features", Facet, list(Features)),
    member(Feature, Features),
    pair_value("$type", Feature, string("app.bsky.richtext.facet#link")),
    pair_value("uri", Feature, string(Uri)),
    pair_value("index", Facet, Index),
    pair_value("byteStart", Index, number(Start)),
    pair_value("byteEnd", Index, number(End)).

%% card_link(+Record, -Uri)
%
% The address of the post's link card.
%
% Read from the record the post was written as, never from the `#view`
% beside it: the two hold one address, and reading both reported half the
% posts on a day as carrying two cards when they carried one. The `#view`
% is not under `record`, so spine_value/3 cannot reach it from here.
card_link(Record, Uri) :-
    spine_value(embed, Record, Embed),
    spine_value(external, Embed, External),
    spine_value(uri, External, Uri).

%% span_within(+Start, +End, +Text)
%
% Whether a facet's span fits the text it claims to annotate. A span that
% does not was never about this string, which is a second guard behind
% spine_value/3 rather than the only one.
span_within(Start, End, Text) :-
    chars_utf8bytes(Text, Bytes),
    length(Bytes, Size),
    Start >= 0,
    Start < End,
    End =< Size.

%% record_links(+Document, +Text, -Urls)
%
% Every address the post's record carries that its text does not spell
% out, without duplicates, facets before the card.
record_links(Document, Text, Urls) :-
    post_record(Document, Record),
    findall(Uri,
            ( facet_link(Record, uri(Uri)-span(Start, End)),
              span_within(Start, End, Text) ),
            FacetUrls),
    findall(Uri, card_link(Record, Uri), CardUrls),
    append(FacetUrls, CardUrls, Found),
    exclude_absent(Found, Text, Absent),
    without_duplicates(Absent, Urls).
record_links(Document, _, []) :-
    \+ post_record(Document, _).

%% shortened_record_links(+Document, +Text, -Urls)
%
% The subset the ledger has any use for. shortened_url_t/2 decides, as it
% does everywhere else: restating that test here would be a second
% opinion to keep in step with the first.
shortened_record_links(Document, Text, Shortened) :-
    record_links(Document, Text, Urls),
    tfilter(shortened_url_t, Urls, Shortened).

exclude_absent([], _, []).
exclude_absent([Url|Urls], Text, Absent) :-
    if_(contains_t(Text, Url),
        exclude_absent(Urls, Text, Absent),
        ( Absent = [Url|Rest],
          exclude_absent(Urls, Text, Rest) )).

%% contains_t(+Haystack, +Needle, -Truth)
contains_t(Haystack, Needle, Truth) :-
    if_(at_start_t(Needle, Haystack),
        Truth = true,
        tail_contains_t(Haystack, Needle, Truth)).

tail_contains_t([], _, false).
tail_contains_t([_|Rest], Needle, Truth) :-
    contains_t(Rest, Needle, Truth).

at_start_t([], _, true).
at_start_t([_|_], [], false).
at_start_t([N|Ns], [H|Hs], Truth) :-
    if_(N = H, at_start_t(Ns, Hs, Truth), Truth = false).

without_duplicates([], []).
without_duplicates([X|Xs], [X|Rest]) :-
    tfilter(dif_t(X), Xs, Remaining),
    without_duplicates(Remaining, Rest).

dif_t(X, Y, Truth) :-
    if_(X = Y, Truth = false, Truth = true).
