#!/usr/bin/env swipl
% usage: swipl 1.pl FILENAME
% https://adventofcode.com/2026/day/1

:- module(aoc2026day1, []).
:- module(aoc2026day1).
:- initialization(main, main).
:- use_module([library(dcg/basics), library(dcg/high_order)]).

load(Filename, Input) :- once(phrase_from_file(load(Input), Filename)).

load(Result) --> sequence(line, Result), eol.
line(ID) --> integer(ID), eol.

sort_by_frequency --> msort, clumped, sort(2, @>=), pairs_keys.

part_one([A, B, C | _], Result) :-
    Result is A * B * C.

part_two --> reverse, part_one.

main([File]) :-
    load(File, Input0),
    sort_by_frequency(Input0, Input),
    part_one(Input, ResultOne),
    writeln(ResultOne),
    part_two(Input, ResultTwo),
    writeln(ResultTwo).
