#!/usr/bin/env swipl
% usage: swipl 10.pl FILENAME
% https://adventofcode.com/2026/day/10

:- module(aoc2026day10, []).
:- module(aoc2026day10).
:- initialization(main, main).
:- use_module([library(clpfd), library(dcg/basics), library(dcg/high_order)]).
:- use_module('../../helpers/helpers.pl', [load_coords/5]).

load(Filename, Regions) :-
    once(phrase_from_file(load(Grids), Filename)),
    maplist([Grid, region(Robots, Shelters, Spaces)] >> (
        convlist([Key - @, Key] >> true, Grid, Robots),
        convlist([Key - 'S', Key] >> true, Grid, Shelters),
        pairs_keys(Grid, Spaces)
    ), Grids, Regions).

load(Result) -->
    sequence(load_coords(aoc2026day10:accept, aoc2026day10:reject), Result), eol, eos.

accept('@') --> "@".
accept('S') --> "S".
accept('.') --> ".".

reject --> "#".

instruction('U', yx(Y0, X), yx(Y, X)) :- Y is Y0 - 1.
instruction('D', yx(Y0, X), yx(Y, X)) :- Y is Y0 + 1.
instruction('L', yx(Y, X0), yx(Y, X)) :- X is X0 - 1.
instruction('R', yx(Y, X0), yx(Y, X)) :- X is X0 + 1.

get_to_shelter(region(Robots, Shelters, Spaces), Instructions) :-
    maplist({Shelters, Spaces} / [R, I] >> solve_part_one(Shelters, Spaces, [R], [R - []], I), Robots, Instructions).

solve_part_one(Shelters, Spaces, Visited0, Queue0, Instructions) :-
    setof(Neighbour - Path, Instr ^ Path0 ^ Robot ^ (
        Path = [Instr | Path0],
        member(Robot - Path0, Queue0),
        instruction(Instr, Robot, Neighbour),
        ord_memberchk(Neighbour, Spaces),
        \+ ord_memberchk(Neighbour, Visited0)
    ), Queue),
    pairs_keys(Queue, Visited1),
    ord_intersect(Visited1, Shelters, Intersection),
    (   Intersection = [ResultKey | _]
    ->  memberchk(ResultKey - Instructions, Queue)
    ;   ord_union(Visited0, Visited1, Visited),
        solve_part_one(Shelters, Spaces, Visited, Queue, Instructions)
    ).

part_one_load --> load, part_one.
part_one(Regions, Result) :-
    findall(MinInstructionCount, (
        member(Region, Regions),
        aggregate_all(min(InstructionCount), (
            get_to_shelter(Region, Instructions),
            maplist(length, Instructions, Lengths),
            sum_list(Lengths, InstructionCount)
        ), MinInstructionCount)
    ), MinInstructionCounts),
    foldl([C, R0, R] >> (R is R0 * C), MinInstructionCounts, 1, Result).

% part_two_load --> load, part_two.
% part_two(Regions, Result) :-
%     false.

main([File]) :-
    load(File, Input),
    part_one(Input, ResultOne),
    writeln(ResultOne).
    % part_two(Input, ResultTwo),
    % writeln(ResultTwo).
