#!/usr/bin/env swipl
% usage: swipl 6.pl FILENAME
% https://adventofcode.com/2026/day/6

:- module(aoc2026day6, []).
:- module(aoc2026day6).
:- initialization(main, main).
:- use_module([library(clpfd), library(dcg/basics), library(dcg/high_order), library(ugraphs)]).
% :- use_module('../../helpers/helpers.pl', [ugraph_graphviz//1]).

load(Filename, Graph) :-
    once(phrase_from_file(graph(Graph0), Filename)),
    transpose_ugraph(Graph0, Graph1),
    ugraph_union(Graph0, Graph1, Graph).

graph(Graph) --> graph([], Graph).

graph(Graph0, Graph) -->
    integer(Key), "-", sequence(integer, ",", Values), eol,
    {   pairs_keys_values(Edges, Keys, Values),
        maplist(=(Key), Keys),
        add_edges(Graph0, Edges, Graph1)
     },
    graph(Graph1, Graph).

graph(Graph, Graph) --> eol.

search(Graph, Visited0, Queue0, Result) :-
    maplist([ID, Ns] >> neighbours(ID, Graph, Ns), Queue0, Queue1),
    flatten(Queue1, Queue2),
    msort(Queue2, Queue3),
    clumped(Queue3, Queue4),
    (   memberchk(ID - 4, Queue4)
    ->  Result = ID
    ;   pairs_keys(Queue4, Queue5),
        sort(Queue5, Queue6),
        ord_subtract(Queue6, Visited0, Queue),
        ord_union(Queue, Visited0, Visited),
        search(Graph, Visited, Queue, Result)
    ).

corners --> convlist([ID - Neighbours, ID] >> length(Neighbours, 2)).

part_one(Graph, Result) :-
    corners(Graph, Queue),
    search(Graph, [], Queue, Result).

main([File]) :-
    load(File, Input),
    % once(phrase(ugraph_graphviz(Input), Dot)),
    % format('~s~n', [Dot]),
    time(part_one(Input, ResultOne)),
    writeln(ResultOne).
    % time(part_two(Input, ResultTwo)),
    % writeln(ResultTwo).
