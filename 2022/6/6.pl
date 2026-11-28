#!/usr/bin/env swipl
% usage: swipl 6.pl FILENAME
% https://adventofcode.com/2022/day/6

:- module(aoc2022day6, []).
:- module(aoc2022day6).
:- initialization(main, main).
:- use_module(library(dcg/basics)).

load(Filename, Input) :- once(phrase_from_file((string(Input), eol), Filename)).

solve(N, List, Result) :- solve(N, List, 0, Result).

solve(N, List, R0, R) :-
    length(Prefix, N),
    prefix(Prefix, List),
    sort(Prefix, Sorted),
    length(Sorted, N),
    !,
    R is R0 + N.

solve(N, [_ | List], R0, R) :-
    succ(R0, R1),
    solve(N, List, R1, R).

part_one --> solve(4).
part_two --> solve(14).

main([File]) :-
    load(File, Input),
    part_one(Input, ResultOne),
    writeln(ResultOne),
    part_two(Input, ResultTwo),
    writeln(ResultTwo).
