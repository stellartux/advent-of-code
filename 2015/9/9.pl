#!/usr/bin/env swipl
% usage: swipl 9.pl FILENAME
% https://adventofcode.com/2015/day/9

:- module(aoc2015day9, []).
:- module(aoc2015day9).
:- initialization(main, main).
:- use_module([library(dcg/basics), library(dcg/high_order)]).
:- use_module('../../helpers/wgraphs.pl', [
    vertices_edges_to_wgraph/3,
    wgraph_gen/4,
    wgraph_transpose/2,
    wgraph_union/3,
    wgraph_vertices/2
]).

load(Filename, WGraph) :-
    once(phrase_from_file(load(Edges), Filename)),
    vertices_edges_to_wgraph([], Edges, WGraph0),
    wgraph_transpose(WGraph0, WGraph1),
    wgraph_union(WGraph0, WGraph1, WGraph).

load(Edges) --> sequence(edge, Edges), eol, eos.

edge(Here - (There - Distance)) -->
    place(Here), " to ", place(There), " = ", integer(Distance), eol.

place(Name) --> nonblanks(Name0), { atom_codes(Name, Name0) }.

pairwise(Values, Pairs) :-
    once(append(Values0, [_], Values)),
    Values = [_ | Values1],
    pairs_keys_values(Pairs, Values0, Values1).

solve(WGraph, Result) :-
    wgraph_vertices(WGraph, Vertices),
    aggregate_all(t(min(Distance), max(Distance)), (
        permutation(Vertices, Path),
        pairwise(Path, Pairs),
        maplist({WGraph} / [L - R, W] >> wgraph_gen(WGraph, L, R, W), Pairs, Weights),
        sum_list(Weights, Distance)
    ), Result).

main([File]) :-
    load(File, Input),
    solve(Input, t(ResultOne, ResultTwo)),
    writeln(ResultOne),
    writeln(ResultTwo).
