:- module(feed_post_shapes_test, [run_test/0]).

:- use_module(library(assoc)).
:- use_module(library(format)).
:- use_module(library(lists)).
:- use_module('quads', [run_quads/2]).

:- use_module('../src/domain/events/app/bsky/feed/event_getAuthorFeed', [
    insert_record_args/9
]).

/*
Regression: two feed post shapes made getAuthorFeed give up on the
rest of an account's feed.

  1. A JSON null anywhere in the post (`"external": null` in a
     quoted post's embed): insert_record_args/9 must decode the post.

  2. An author handle longer than 32 characters, as handles bridged
     from Mastodon are (<user>.<instance>.ap.brid.gy).
     publication.screen_name and weaving_status.ust_full_name are
     varchar(32): insert_record_args/9 must label such a post
     malformed so the per-post catch skips it; a handle of exactly
     32 characters still fits.

A video's still and its proportions are kept in the stored document:
readers of the store illustrate the post with them.
*/

make_post(Handle, Embed, Post) :-
    Post = pairs([
        string("post")-pairs([
            string("uri")-string("at://did:plc:probe/app.bsky.feed.post/probe"),
            string("author")-pairs([
                string("did")-string("did:plc:probe"),
                string("handle")-string(Handle)
            ]),
            string("likeCount")-number(1),
            string("repostCount")-number(1),
            string("record")-pairs([
                string("text")-string("hello"),
                string("createdAt")-string("2026-05-25T00:00:00Z")
            ]),
            string("embed")-Embed
        ])
    ]).

null_embed(pairs([
    string("record")-pairs([
        string("value")-pairs([
            string("embed")-pairs([
                string("external")-null,
                string("record")-null
            ])
        ])
    ])
])).

no_embed(pairs([])).

video_embed(pairs([
    string("$type")-string("app.bsky.embed.video#view"),
    string("cid")-string("probe"),
    string("playlist")-string("https://video.bsky.app/watch/did%3Aplc%3Aprobe/probe/playlist.m3u8"),
    string("thumbnail")-string("https://video.bsky.app/watch/did%3Aplc%3Aprobe/probe/thumbnail.jpg"),
    string("aspectRatio")-pairs([
        string("width")-number(1080),
        string("height")-number(1920)
    ])
])).

% A post whose optional field is JSON null, and one whose required
% field is.
null_display_name_post(pairs([
    string("post")-pairs([
        string("uri")-string("at://did:plc:probe/app.bsky.feed.post/probe"),
        string("author")-pairs([
            string("handle")-string("probe.bsky.social"),
            string("displayName")-null
        ]),
        string("record")-pairs([
            string("text")-string("hello"),
            string("createdAt")-string("2026-05-25T00:00:00Z")
        ])
    ])
])).

null_text_post(pairs([
    string("post")-pairs([
        string("uri")-string("at://did:plc:probe/app.bsky.feed.post/probe"),
        string("author")-pairs([string("handle")-string("probe.bsky.social")]),
        string("record")-pairs([
            string("text")-null,
            string("createdAt")-string("2026-05-25T00:00:00Z")
        ])
    ])
])).

% A post holding JSON nulls decodes.
?- null_embed(Embed),
   make_post("probe.bsky.social", Embed, Post),
   insert_record_args(Post, _DisplayName, Handle, _Text, _Uri, _CreatedAt, _Links, _Facets, _Embeds).
   Handle = "probe.bsky.social".

% A video keeps its still and its proportions in the stored document.
?- video_embed(Embed),
   make_post("probe.bsky.social", Embed, Post),
   insert_record_args(Post, _DisplayName, _Handle, _Text, _AuthorAvatar, _Payload, _URI, _CreatedAt, _Popularity),
   get_assoc(embed, _Payload, _Stored),
   get_assoc(thumbnail, _Stored, Still),
   get_assoc(aspectRatio, _Stored, _Shape),
   get_assoc(width, _Shape, Width),
   get_assoc(height, _Shape, Height).
   Still = "https://video.bsky.app/watch/did%3Aplc%3Aprobe/probe/thumbnail.jpg",
   Width = 1080,
   Height = 1920.

% A null optional field takes its default rather than the null.
?- null_display_name_post(Post),
   insert_record_args(Post, DisplayName, _Handle, _Text, _Uri, _CreatedAt, _Links, _Facets, _Embeds).
   DisplayName = "".

% A null required field labels the post malformed, naming the field.
?- null_text_post(Post),
   catch(insert_record_args(Post, _DisplayName, _Handle, _Text, _Uri, _CreatedAt, _Links, _Facets, _Embeds),
         E,
         true).
   E = malformed_post(missing_field(text)).

% A handle of 32 characters is kept, and one of 34 is not.
?- length(Fits, 32),
   maplist(=(a), Fits),
   no_embed(NoEmbed),
   make_post(Fits, NoEmbed, Post),
   insert_record_args(Post, _DisplayName, Handle, _Text, _Uri, _CreatedAt, _Links, _Facets, _Embeds).
   Handle = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa".

?- no_embed(NoEmbed),
   make_post("someone.mastodon.social.ap.brid.gy", NoEmbed, Post),
   catch(insert_record_args(Post, _DisplayName, _Handle, _Text, _Uri, _CreatedAt, _Links, _Facets, _Embeds),
         E,
         true).
   E = malformed_post(handle_too_long("someone.mastodon.social.ap.brid.gy")).

run_test :-
    run_quads("tests/feed_post_shapes_test.pl", feed_post_shapes_test).

:- initialization(run_test).
