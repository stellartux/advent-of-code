#!/usr/bin/env swipl
% usage: swipl 3.pl FILENAME
% https://adventofcode.com/2026/day/3

:- module(aoc2026day3, []).
:- module(aoc2026day3).
:- initialization(main, main).
:- use_module([library(dcg/basics), library(dcg/high_order)]).

load(Filename, Input) :- once(phrase_from_file(load(Input), Filename)).

load(Result) --> sequence(line, Result), eol.
line(Tiles) --> sequence(tile, Tiles), { Tiles \= [] }, eol.

tile(#)   --> "#".
tile('.') --> ".".

part_one(Input, Result) :-
    aggregate_all(count, (
        nth1(Top, Input, TopRow),
        nth1(Left, TopRow, #),
        nth1(Right, TopRow, #),
        Right > Left,
        Bottom is Top + Right - Left,
        nth1(Bottom, Input, BottomRow),
        nth1(Left, BottomRow, #),
        nth1(Right, BottomRow, #)
    ), Result).

part_two(Input, Result) :-
    aggregate_all(count, (
        nth1(Y1, Input, Row1),
        nth1(X1, Row1, #),
        nth1(Y2, Input, Row2),
        Y2 >= Y1,
        nth1(X2, Row2, #),
        X2 > X1,
        DY is Y2 - Y1,
        DX is X2 - X1,
        Y3 is Y2 + DX,
        nth1(Y3, Input, Row4),
        X3 is X2 - DY,
        nth1(X3, Row4, #),
        Y4 is Y1 + DX,
        nth1(Y4, Input, Row3),
        X4 is X1 - DY,
        nth1(X4, Row3, #)
    ), Result).

main([File]) :-
    load(File, Input),
    time(part_one(Input, ResultOne)),
    writeln(ResultOne),
    time(part_two(Input, ResultTwo)),
    writeln(ResultTwo).
