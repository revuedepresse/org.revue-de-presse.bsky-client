:- module(refresh_avatar_sql_test, [main/0]).

:- use_module(library(lists)).

:- use_module('../src/infrastructure/repository/repository_list_item_queries', [
    psql_refresh_avatar_sql/3,
    refresh_avatar_sql/1
]).
:- use_module('quads', [run_quads/2]).

/*
An avatar address names one particular picture, so an outlet that
changes its avatar strands every address recorded before the change:
the picture behind it is collected upstream and answers 404 for good.
Reproduced on an outlet drawn beside the day's highlights, whose
recorded address answered 404 while its account's current one answered
200.

The address is written onto `weaving_user` when an outlet is first
recorded and never again, so a column that could be refreshed was left
holding whatever was true the day the outlet was first seen. A handle
that changes is already reconciled on every sighting, by
update_handle_if_renamed/4; the avatar never got the same treatment.

The statement writes only when the address differs, so a sighting of an
outlet whose avatar has not moved costs a matched row and no write.
IS DISTINCT FROM rather than <>, because a row that has never held an
avatar holds NULL, and `NULL <> 'x'` is NULL rather than true -- which
would leave exactly the rows most in need of a first address untouched.
*/

% A sighting that carries no avatar must not erase a good address: the
% blank the reader stands in for an omitted key is refused.
?- refresh_avatar_sql(SQL), append(_, "AND BTRIM($1::text) <> ''", SQL).
   true.

?- refresh_avatar_sql(SQL).
   SQL = "UPDATE public.weaving_user SET usr_avatar = $1::text WHERE usr_twitter_id = $2::text AND usr_avatar IS DISTINCT FROM $1::text AND BTRIM($1::text) <> ''".

?- psql_refresh_avatar_sql("https://cdn.example/a.jpg", "did:plc:x", SQL).
   SQL = "UPDATE public.weaving_user SET usr_avatar = 'https://cdn.example/a.jpg' WHERE usr_twitter_id = 'did:plc:x' AND usr_avatar IS DISTINCT FROM 'https://cdn.example/a.jpg' AND BTRIM('https://cdn.example/a.jpg') <> '';".

main :-
    run_quads("tests/refresh_avatar_sql_test.pl", refresh_avatar_sql_test).

:- initialization(main).
