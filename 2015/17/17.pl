#!/usr/bin/env swipl
% usage: swipl 17.pl FILENAME
% https://adventofcode.com/2015/day/17

:- module(aoc2015day17, []).
:- module(aoc2015day17).
:- initialization(main, main).
:- use_module([library(clpfd), library(dcg/basics), library(dcg/high_order)]).

load(Filename, Input) :- once(phrase_from_file(load(Input), Filename)).

load(Result) --> sequence(line, Result), eol, eos.
line(Int) --> integer(Int), eol.

solve(Target, Input, 1) :- member(Target, Input).
solve(Target, Input, Result) :-
    length(Input, InputLength),
    between(2, InputLength, Result),
    length(Vars, Result),
    length(Indices, Result),
    Indices ins 1..InputLength,
    chain(Indices, #<),
    maplist({Input} / [I, V] >> element(I, Input, V), Indices, Vars),
    sum(Vars, #=, Target),
    label(Indices).

part_one(Target, Input, Result) :-
    aggregate_all(count, solve(Target, Input, _), Result).

part_two(Target, Input, Result) :-
    once(solve(Target, Input, MinResult)),
    aggregate_all(count, solve(Target, Input, MinResult), Result).

main([File]) :-
    load(File, Input),
    (   sub_atom(File, _, _, _, example)
    ->  Target = 25
    ;   Target = 150
    ),
    time(part_one(Target, Input, ResultOne)),
    writeln(ResultOne),
    time(part_two(Target, Input, ResultTwo)),
    writeln(ResultTwo).
