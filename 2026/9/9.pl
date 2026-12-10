#!/usr/bin/env swipl
% usage: swipl 9.pl FILENAME
% https://adventofcode.com/2026/day/9

:- module(aoc2026day9, []).
:- module(aoc2026day9).
:- initialization(main, main).
:- use_module([library(clpfd), library(dcg/basics), library(dcg/high_order)]).
:- use_module('../../helpers/helpers.pl', [map_grid0/2, map_grid0/3, yxth0/3]).

load(Filename, Input) :- once(phrase_from_file(load(Input), Filename)).

load(Result) --> sequence(line, Result), eol, eos.

line(Line) --> sequence(tile, Line), { Line \= [] }, eol.

tile(0)    --> "#".
tile(2)    --> "|".
tile(3)    --> "-".
tile(5)    --> "F".
tile(7)    --> "7".
tile(11)   --> "L".
tile(13)   --> "J".
tile(Tile) --> ".", { Tile in 2 \/ 3 \/ 5 \/ 7 \/ 11 \/ 13 }.

constrain_neighbours(Grid, yx(Y, X), Tile) :-
    YU is Y - 1,
    YD is Y + 1,
    XL is X - 1,
    XR is X + 1,
    (   yxth0(yx(YU, X), Grid, Up)
    ->  constrain_vertical(Tile, Up)
    ;   constrain_top(Tile)
    ),
    (   yxth0(yx(YD, X), Grid, Down)
    ->  constrain_vertical(Down, Tile)
    ;   constrain_bottom(Tile)
    ),
    (   yxth0(yx(Y, XL), Grid, Left)
    ->  constrain_horizontal(Left, Tile)
    ;   constrain_left(Tile)
    ),
    (   yxth0(yx(Y, XR), Grid, Right)
    ->  constrain_horizontal(Tile, Right)
    ;   constrain_right(Tile)
    ).

constrain_vertical(Below, Above) :-
    Below in 0 \/ 3 \/ 5 \/ 7 #<==> Above in 0 \/ 3 \/ 11 \/ 13,
    Below in 2 \/ 11 \/ 13    #<==> Above in 2 \/ 5 \/ 7.

constrain_horizontal(Left, Right) :-
    Left in 0 \/ 2 \/ 7 \/ 13 #<==> Right in 0 \/ 2 \/ 5 \/ 11,
    Left in 3 \/ 5 \/ 11      #<==> Right in 3 \/ 7 \/ 13.

constrain_top(Tile)    :- Tile in 0 \/ 3 \/  5 \/  7.
constrain_bottom(Tile) :- Tile in 0 \/ 3 \/ 11 \/ 13.
constrain_left(Tile)   :- Tile in 0 \/ 2 \/  5 \/ 11.
constrain_right(Tile)  :- Tile in 0 \/ 2 \/  7 \/ 13.

apply_constraints(Grid, Grid) :-
    map_grid0(constrain_neighbours(Grid), Grid).

print_factor(yx(Y, X), Base, PrintTime) :-
    PositionFactor #= 1 + Y + X * 1000,
    PrintTime #= PositionFactor * Base.

part_one -->
    apply_constraints,
    map_grid0(print_factor),
    flatten,
    include(integer),
    sum_list.

main([File]) :-
    load(File, Input),
    part_one(Input, ResultOne),
    writeln(ResultOne).
    % part_two(Input, ResultTwo),
    % writeln(ResultTwo).
