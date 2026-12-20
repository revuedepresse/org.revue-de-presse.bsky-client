:- module(malformed_post_skip_test, [run_test/0]).

:- use_module(library(format)).
:- use_module(library(lists)).

:- use_module('../src/domain/events/app/bsky/feed/event_getAuthorFeed', [
    insert_record_args/9
]).
:- use_module('quads', [run_quads/2]).

/*
Regression: insert_record_args/9 must not silently fail when the
Bluesky API omits a field. The bare get_assoc/3 chain it used to
run aborted the maplist over the page feed on the first post that
came back without likeCount / repostCount / displayName / avatar,
and the outer iterate_or_report_failure/6 then surfaced the page
as maplist_silently_failed_over_feed(15) at the worker boundary.

The captured production trace for lemonde.fr (PG_BACKEND=wire,
2026-05-25) showed two posts already-indexed throws followed by
maplist_silently_failed_over_feed(15), consistent with a feed
where one mid-page post triggered the silent assoc miss and the
deeper-page failure unwind then backtracked through the catch
handler's reif:=/3 second solution.

Cases:

  1. Post missing likeCount / repostCount / displayName / avatar
     -- the four fields the Bluesky API omits at zero/empty
     values. insert_record_args/9 must succeed with defaults
     (0 / 0 / [] / []) instead of silently failing.

  2. Post missing record.text -- a record without text is a
     repost / quote shape we cannot store. insert_record_args/9
     must throw malformed_post(missing_field(text)) so the
     per-post catch in onGetAuthorFeed/4 routes around it.

  3. Post missing top-level uri -- structural breakage. Must
     throw malformed_post(missing_field(uri)).
*/

%% Construct a synthetic feed post with full author + record.
make_complete_post(Post) :-
    Post = pairs([
        string("post")-pairs([
            string("uri")-string("at://probe-complete"),
            string("author")-pairs([
                string("did")-string("did:plc:probe"),
                string("handle")-string("probe.bsky.social"),
                string("displayName")-string("Probe"),
                string("avatar")-string("https://probe.example/x.png")
            ]),
            string("likeCount")-number(5),
            string("repostCount")-number(2),
            string("record")-pairs([
                string("text")-string("hello"),
                string("createdAt")-string("2026-05-25T00:00:00Z")
            ])
        ])
    ]).

%% Same shape, but the four Bluesky-omitted-at-zero fields are
%% absent from both the author and the post object.
make_post_missing_optional_fields(Post) :-
    Post = pairs([
        string("post")-pairs([
            string("uri")-string("at://probe-optional"),
            string("author")-pairs([
                string("did")-string("did:plc:probe"),
                string("handle")-string("probe.bsky.social")
            ]),
            string("record")-pairs([
                string("text")-string("hello"),
                string("createdAt")-string("2026-05-25T00:00:00Z")
            ])
        ])
    ]).

%% record.text deliberately absent (mimics a repost/quote record).
make_post_missing_record_text(Post) :-
    Post = pairs([
        string("post")-pairs([
            string("uri")-string("at://probe-no-text"),
            string("author")-pairs([
                string("did")-string("did:plc:probe"),
                string("handle")-string("probe.bsky.social"),
                string("displayName")-string("Probe"),
                string("avatar")-string("https://probe.example/x.png")
            ]),
            string("likeCount")-number(0),
            string("repostCount")-number(0),
            string("record")-pairs([
                string("createdAt")-string("2026-05-25T00:00:00Z")
            ])
        ])
    ]).

%% Top-level uri absent.
make_post_missing_uri(Post) :-
    Post = pairs([
        string("post")-pairs([
            string("author")-pairs([
                string("did")-string("did:plc:probe"),
                string("handle")-string("probe.bsky.social"),
                string("displayName")-string("Probe"),
                string("avatar")-string("https://probe.example/x.png")
            ]),
            string("likeCount")-number(0),
            string("repostCount")-number(0),
            string("record")-pairs([
                string("text")-string("hello"),
                string("createdAt")-string("2026-05-25T00:00:00Z")
            ])
        ])
    ]).

% Optional fields default rather than throwing, and the rest of the post
% still comes through.
?- make_post_missing_optional_fields(Post),
   insert_record_args(Post, DisplayName, Handle, Text, AuthorAvatar, _Payload, URI,
                      CreatedAt, likes(LikeCount)-reposts(RepostCount)).
   DisplayName = "", AuthorAvatar = "", LikeCount = 0, RepostCount = 0,
   Handle = "probe.bsky.social", URI = "at://probe-optional", Text = "hello",
   CreatedAt = "2026-05-25T00:00:00Z".

% A missing required field is labelled, naming the field, rather than
% silently succeeding.
?- make_post_missing_record_text(Post),
   catch(insert_record_args(Post, _DisplayName, _Handle, _Text, _Avatar, _Payload, _URI,
                            _CreatedAt, likes(_LikeCount)-reposts(_RepostCount)),
         Err,
         true).
   Err = malformed_post(missing_field(text)).

?- make_post_missing_uri(Post),
   catch(insert_record_args(Post, _DisplayName, _Handle, _Text, _Avatar, _Payload, _URI,
                            _CreatedAt, likes(_LikeCount)-reposts(_RepostCount)),
         Err,
         true).
   Err = malformed_post(missing_field(uri)).

% A complete post still gives up every field.
?- make_complete_post(Post),
   insert_record_args(Post, DisplayName, Handle, Text, AuthorAvatar, _Payload, URI,
                      CreatedAt, likes(LikeCount)-reposts(RepostCount)).
   DisplayName = "Probe", Handle = "probe.bsky.social",
   AuthorAvatar = "https://probe.example/x.png", LikeCount = 5, RepostCount = 2,
   URI = "at://probe-complete", Text = "hello", CreatedAt = "2026-05-25T00:00:00Z".

run_test :-
    run_quads("tests/malformed_post_skip_test.pl", malformed_post_skip_test).

:- initialization(run_test).
