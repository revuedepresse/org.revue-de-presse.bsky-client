:- module(record_links_test, [run_test/0]).

:- use_module(library(charsio)).
:- use_module(library(dif)).
:- use_module(library(format)).
:- use_module(library(lists)).

:- use_module('../src/infrastructure/link/record_links', [
    card_link/2,
    facet_link/2,
    post_record/2,
    record_links/3,
    shortened_record_links/3,
    span_within/3,
    spine_value/3
]).

/*
The record shapes a post's own link has to be told apart from.

Each fixture is a cut-down `publication.document`, written as the
collector writes it: maps are `t(Key, Value, Balance, Left, Right)` with
the atom `t` for the empty map, and a facet is a `pairs([...])` block
with string keys. The arity matters -- a four-argument node is not one of
these maps -- so the fixtures are kept in that shape rather than
abbreviated.

The negative cases are the three things shaped exactly like a post's own
link: the author's bio facets, a quoted post's card, and the `#view`
copy of a card beside the record form. All three are excluded
structurally, by spine_value/3 never descending into a value, and the
tests below are what say so.
*/

% A facet over a truncated display stub. The text ends in
% `www.telerama.fr/television/...`, which has no scheme and which no
% linkifier will make clickable; the address itself is only in the record.
%
% The author carries a facet of its own, over a bio, whose span happens to
% fit this post's text. That is deliberate: it means span_within/3 cannot
% be what excludes it, so the test is about the scoping.
facet_document(
    "t(record,\
       t(facets,[pairs([string(\"features\")-list([pairs([\
         string(\"$type\")-string(\"app.bsky.richtext.facet#link\"),\
         string(\"uri\")-string(\"https://www.telerama.fr/television/ce-soir.php\")])]),\
         string(\"index\")-pairs([string(\"byteEnd\")-number(35),\
                                 string(\"byteStart\")-number(5)])])],-,t,t),\
       -,\
       t(author,\
         t(facets,[pairs([string(\"features\")-list([pairs([\
           string(\"$type\")-string(\"app.bsky.richtext.facet#link\"),\
           string(\"uri\")-string(\"https://example.tv/chaine\")])]),\
           string(\"index\")-pairs([string(\"byteEnd\")-number(9),\
                                   string(\"byteStart\")-number(2)])])],-,t,t),\
         -,t,t),\
       t)"
).
facet_text("Voir www.telerama.fr/television/...").

% A link card. The same address is stored twice, once in the `#view`
% beside the post and once in the record the post was written as, and
% reading both reported half the posts on a day as carrying two cards.
% The title carries an unbalanced bracket, which is what a term read
% survives and a bracket scan does not.
card_document(
    "t(embed,\
       t(external,t(title,\"Un titre (ouvert\",<,t,\
                    t(uri,\"https://l.lavoixdunord.fr/zz\",-,t,t)),\
         <,t('$type',\"app.bsky.embed.external#view\",-,t,t),t),\
       -,\
       t(record,\
         t(embed,\
           t(external,t(title,\"Un titre (ouvert\",<,t,\
                        t(uri,\"https://l.lavoixdunord.fr/zz\",-,t,t)),\
             <,t('$type',\"app.bsky.embed.external\",-,t,t),t),\
           -,t,t),\
         -,t,t),\
       t)"
).
card_text("Trois lignes").

% A quoted post's card hangs off `embed`, not off the record this post was
% written as.
quote_document(
    "t(embed,\
       t(record,t(embeds,[pairs([string(\"external\")-pairs([\
         string(\"uri\")-string(\"https://l.example.fr/quoted\")])])],-,t,t),\
         -,t,t),\
       -,\
       t(record,t(text,\"A lire.\",-,t,t),-,t,t),\
       t)"
).

% A facet whose span does not fit the text was never about this string.
stray_span_document(
    "t(record,\
       t(facets,[pairs([string(\"features\")-list([pairs([\
         string(\"$type\")-string(\"app.bsky.richtext.facet#link\"),\
         string(\"uri\")-string(\"https://l.example.fr/stray\")])]),\
         string(\"index\")-pairs([string(\"byteEnd\")-number(980),\
                                 string(\"byteStart\")-number(900)])])],-,t,t),\
       -,t,t)"
).

% A post whose text already spells the address out needs nothing added.
inline_document(
    "t(record,\
       t(facets,[pairs([string(\"features\")-list([pairs([\
         string(\"$type\")-string(\"app.bsky.richtext.facet#link\"),\
         string(\"uri\")-string(\"https://l.example.fr/abc\")])]),\
         string(\"index\")-pairs([string(\"byteEnd\")-number(28),\
                                 string(\"byteStart\")-number(5)])])],-,t,t),\
       -,t,t)"
).
inline_text("Voir https://l.example.fr/abc").

%% item_of(+Document, -Item)
%
% The whole feed item, not just the post's record: the scoping checks
% below are about what cannot be reached from the top.
item_of(Document, Item) :-
    append(Document, ".", Readable),
    read_term_from_chars(Readable, Item, []).

run_test :-
    findall(Failure, failure(Failure), Failures),
    report(Failures).

report([]) :-
    format("record_links: all checks pass~n", []).
report([Failure|Failures]) :-
    length([Failure|Failures], Count),
    format("record_links: ~d failure(s)~n", [Count]),
    report_each([Failure|Failures]).

report_each([]).
report_each([Failure|Failures]) :-
    format("  ~w~n", [Failure]),
    report_each(Failures).

%% failure(-Description)
%
% One solution per check that did not hold.

% The post's own facet is read, and the author's is not.
failure(facet_link_not_read(Urls)) :-
    facet_document(Document),
    facet_text(Text),
    record_links(Document, Text, Urls),
    dif(Urls, ["https://www.telerama.fr/television/ce-soir.php"]).

% The span the facet annotates is the dead stub in the text.
failure(span_is_not_the_stub(Stub)) :-
    facet_document(Document),
    facet_text(Text),
    post_record(Document, Record),
    facet_link(Record, uri(_)-span(Start, End)),
    length(Prefix, Start),
    append(Prefix, Rest, Text),
    Length is End - Start,
    length(Stub, Length),
    append(Stub, _, Rest),
    dif(Stub, "www.telerama.fr/television/...").

% A facet post has no card.
failure(facet_post_has_a_card(Uri)) :-
    facet_document(Document),
    post_record(Document, Record),
    card_link(Record, Uri).

% The card is read once, from the record and not from the `#view`.
failure(card_not_read_once(Urls)) :-
    card_document(Document),
    card_text(Text),
    record_links(Document, Text, Urls),
    dif(Urls, ["https://l.lavoixdunord.fr/zz"]).

% A card post has no facet.
failure(card_post_has_a_facet(Uri)) :-
    card_document(Document),
    post_record(Document, Record),
    facet_link(Record, uri(Uri)-span(_, _)).

% A quoted post's card is not this post's.
failure(quoted_card_was_read(Urls)) :-
    quote_document(Document),
    record_links(Document, "A lire.", Urls),
    dif(Urls, []).

% A span that does not fit the text is dropped.
failure(stray_span_was_kept(Urls)) :-
    stray_span_document(Document),
    record_links(Document, "Court.", Urls),
    dif(Urls, []).

% span_within/3 counts bytes, not characters. This text is 31 characters
% and 34 bytes, so a span of 34 fits only if bytes are what is counted.
failure(span_counted_in_characters) :-
    \+ span_within(0, 34, "Un été à l’île d’Oléron ici"),
    true.

% An address the text already spells out is not offered again.
failure(inline_address_offered_again(Urls)) :-
    inline_document(Document),
    inline_text(Text),
    record_links(Document, Text, Urls),
    dif(Urls, []).

% A blob that is not one of these maps yields nothing rather than raising.
failure(no_record_did_not_yield_nothing(Urls)) :-
    record_links("t(labels,[],-,t,t)", "Court.", Urls),
    dif(Urls, []).

% shortened_record_links/3 keeps what the ledger wants and drops the rest,
% by shortened_url_t/2 and not by a second opinion about it.
failure(shortener_not_kept(Urls)) :-
    card_document(Document),
    card_text(Text),
    shortened_record_links(Document, Text, Urls),
    dif(Urls, ["https://l.lavoixdunord.fr/zz"]).

failure(full_address_not_dropped(Urls)) :-
    facet_document(Document),
    facet_text(Text),
    shortened_record_links(Document, Text, Urls),
    dif(Urls, []).

% A key that exists only inside another key's value must not be reachable
% from the map that holds it. Both `facets` here belong to values -- the
% post's record and the author -- so neither is on the item's own spine.
% Without this, a spine_value/3 that descended into values would still
% pass every check above, because post_record/2 happens to find the
% post's own record first and nothing backtracks into it.
failure(spine_reached_into_a_value) :-
    facet_document(Document),
    item_of(Document, Item),
    spine_value(facets, Item, _).

% `record` appears twice in a quote post: once on the item's spine, which
% is this post's, and once inside the value under `embed`, which is the
% quoted post's. Exactly one of them is reachable.
failure(spine_found_more_than_one_record(Count)) :-
    quote_document(Document),
    item_of(Document, Item),
    findall(Record, spine_value(record, Item, Record), Records),
    length(Records, Count),
    dif(Count, 1).
