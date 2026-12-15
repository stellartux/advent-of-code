% https://systemscheck.dev/missions/6

:- module(systemcheckmission6, []).
:- module(systemcheckmission6).
:- use_module([library(clpfd), library(dcg/basics), library(dcg/high_order)]).

load(Filepath, Input) :- once(phrase_from_file(load(Input), Filepath)).

load(Input) --> sequence(line, Input), eos.

line(asteroid(X, Y, VX, VY)) --> integer(X), ",", integer(Y), " ", integer(VX), ",", integer(VY), eol.

count_collisions(ShipX, Input, Result) :-
    aggregate_all(count, (
        member(asteroid(X, Y, VX, VY), Input),
        X + T * VX #= ShipX,
        Y + T * VY #= T
    ), Result).

part_one_load --> load, part_one.

part_one --> count_collisions(0).

part_two_load --> load, part_two.

part_two(Input, Result) :-
    aggregate_all(min(Collisions), (
        between(-10, 10, X),
        count_collisions(X, Input, Collisions)
    ), Result).
