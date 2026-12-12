#!/usr/bin/env swipl
% usage: swipl 11.pl FILENAME
% https://adventofcode.com/2026/day/11

:- module(aoc2026day11, []).
:- module(aoc2026day11).
:- initialization(main, main).
:- use_module([library(clpfd), library(dcg/basics), library(dcg/high_order)]).

load(Filename, Input) :- once(phrase_from_file(load(Input), Filename)).

load(Result) --> sequence(instruction, Result), eol, eos.

instruction(Instr) -->
    head(Instr0),
    ( " if ", tail(Cond), { Instr = cond(Cond, Instr0) }
    | { Instr0 = Instr }
    ),
    eol.

head(Instr) -->
    "acc = ",
    (   "acc + ", integer(N), { Instr = acc_plus(N) }
    |   integer(N), " - acc", { Instr = acc_minus(N) }
    ).

tail(cmp(Op, Integer)) --> "acc ", comp_type(Op), " ", integer(Integer).

comp_type(<) --> "<".
comp_type(>) --> ">".

cmp(Op, N, Acc) :- compare(Op, Acc, N).

acc_plus(N, A0, A) :- A #= A0 + N.
acc_minus(N, A0, A) :- A #= N - A0.

cond(Cmp, Cmd, A0, A) :-
    (   call(Cmp, A0)
    ->  call(Cmd, A0, A)
    ;   A0 = A
    ).

part_one(Input, Result) :-
    foldl(call, Input, 2026, Result).

main([File]) :-
    load(File, Input),
    part_one(Input, ResultOne),
    writeln(ResultOne).
