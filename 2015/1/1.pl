#!/usr/bin/env swipl
% usage: swipl 1.pl FILENAME
% https://adventofcode.com/2015/day/1

:- module(aoc2015day1, []).
:- module(aoc2015day1).
:- initialization(main, main).
:- use_module(library(dcg/basics)).

solve(Filename, ResultOne, ResultTwo) :-
    once(phrase_from_file(solve(0, 0, ResultOne, ResultTwo), Filename)).

solve(Step0, Floor0, Floor, Basement) --> "(",
    {   Floor1 is Floor0 + 1,
        Step is Step0 + 1
    },
    solve(Step, Floor1, Floor, Basement).

solve(Step0, Floor0, Floor, Basement) --> ")",
    {   Floor1 is Floor0 - 1,
        Step is Step0 + 1,
        (   Floor1 = -1, var(Basement)
        ->  Basement = Step
        ;   true
        )
    },
    solve(Step, Floor1, Floor, Basement).

solve(_, Floor, Floor, _) --> eol, eos.

main([File]) :-
    solve(File, ResultOne, ResultTwo),
    writeln(ResultOne),
    writeln(ResultTwo).
