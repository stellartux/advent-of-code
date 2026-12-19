#!/usr/bin/env swipl
% usage: swipl 18.pl FILENAME
% https://adventofcode.com/2015/day/18

:- module(aoc2015day18, []).
:- module(aoc2015day18).
:- initialization(main, main).
:- use_module([library(dcg/basics), library(dcg/high_order)]).
:- use_module('../../helpers/helpers.pl', [
    fixate/3,
    map_grid0/3,
    von_neumann_neighbourhood/2,
    yxth0/3
]).

load(Filename, Input) :- once(phrase_from_file(load(Input), Filename)).
load(Result) --> sequence(row, Result), eol, eos.
row(Row) --> nonblanks(Row), { Row \== [] }, eol.

step_one(Grid0, Grid) :-
    map_grid0(step_one_(Grid0), Grid0, Grid).

step_one_(Grid, YX0, Value0, Value) :-
    aggregate_all(count, (
        von_neumann_neighbourhood(YX0, YX),
        yxth0(YX, Grid, 0'#)
    ), NeighbourCount),
    (   ( NeighbourCount == 3 ; NeighbourCount == 2, Value0 == 0'# )
    ->  Value = 0'#
    ;   Value = 0'.
    ).

solve(Step, N0, Grid0, Result) :-
    succ(N0, N),
    call_nth(fixate(Step, Grid0, Grid), N),
    aggregate_all(count, (
        member(Row, Grid),
        member(0'#, Row)
    ), Result).

part_one(N) --> solve(step_one, N).

replace_corners --> first_and_last(first_and_last(replace_corner)).

first_and_last(Fn, Row0, Row) :-
    once(append([First0 | Middle], [Last0], Row0)),
    call(Fn, Last0, Last),
    call(Fn, First0, First),
    once(append([First | Middle], [Last], Row)).

replace_corner(_, 0'#).

step_two --> step_one, replace_corners.

part_two(N) --> replace_corners, solve(step_two, N).

main([File]) :-
    load(File, Input),
    (   sub_atom(File, _, _, _, example)
    ->  N1 = 4, N2 = 4
    ;   N1 = 100, N2 = 100
    ),
    time(part_one(N1, Input, ResultOne)),
    writeln(ResultOne),
    time(part_two(N2, Input, ResultTwo)),
    writeln(ResultTwo).
