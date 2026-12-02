#!/usr/bin/env swipl
% usage: swipl 2.pl FILENAME
% https://adventofcode.com/2026/day/2

:- module(aoc2026day2, []).
:- module(aoc2026day2).
:- initialization(main, main).
:- use_module([library(dcg/basics), library(dcg/high_order)]).

load(Filename, Input) :- once(phrase_from_file(load(Input), Filename)).

load(Result) --> nonblanks(Result), eol, eos.

part_one(Input, Result) :-
    append(`roygbv`, List, List),
    part_one_(List, Input, 0, Result).

part_one_(_, [], Result0, Result) :- succ(Result, Result0).
part_one_([L | List], [I | Input], Result0, Result) :-
    succ(Result0, Result1),
    (   L == I
    ->  part_one_(List, Input, Result1, Result)
    ;   part_one_(List, [I | Input], Result1, Result)
    ).

distance(A, B, Distance) :-
    (   A = B
    ->  Distance = 6
    ;   nth0(NA, `roygbv`, A),
        nth0(NB, `roygbv`, B),
        !,
        (   NA < NB
        ->  Distance is NB - NA
        ;   Distance is NB + 6 - NA
        )
    ).

distances(ABs, Distance) :- distances([0'r | ABs], 0, Distance), !.
distances([A, B | ABs], Distance0, Distance) :- !,
    distance(A, B, Distance1),
    Distance2 is Distance0 + Distance1,
    distances([B | ABs], Distance2, Distance).
distances([_], Distance, Distance) :- !.

part_two(Input, Result) :-
    maplist([C, N] >> nth0(N, `rvbgyo`, C), Input, Order),
    pairs_keys_values(Pairs, Input, Order),
    sort(2, @=<, Pairs, Sorted),
    pairs_keys(Sorted, Rearranged),
    distances(Rearranged, Result),
    !.

main([File]) :-
    load(File, Input),
    time(part_one(Input, ResultOne)),
    writeln(ResultOne),
    time(part_two(Input, ResultTwo)),
    writeln(ResultTwo).
