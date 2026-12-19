:- success plus(X, Y, Z) : (nat(X), nat(Y)) => nat(Z).
:- success plus(X, Y, Z) : (ground(X), ground(Y)) => ground(Z).
:- comp plus(X, Y, Z) : (nat(X), nat(Y)) + terminates.
:- comp plus(X, Y, Z) : (nat(X), nat(Y)) + not_fails.
