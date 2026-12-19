#!/usr/bin/env swipl
% usage: swipl 19.pl FILENAME
% https://adventofcode.com/2015/day/19

:- module(aoc2015day19, []).
:- module(aoc2015day19).
:- initialization(main, main).
:- use_module([library(dcg/basics), library(dcg/high_order)]).

load(Filename, Input) :-
    once(phrase_from_file(load(Input), Filename)).

load((Replacements, Molecule)) -->
    sequence(replacement, Replacements), eol, nonblanks(Molecule), eol, eol, eos.

replacement(In - Out) -->
    nonblanks(In), " => ", nonblanks(Out), eol.

step(Replacements, Result) -->
    { member(From - To, Replacements) },
    From,
    { append(To, Tail, Result) },
    remainder(Tail).

step(Replacements, [Head | Result]) -->
    [Head], step(Replacements, Result).

step(Replacements, Molecules, NextMolecules) :-
    setof(NextMolecule, Molecule^(
        member(Molecule, Molecules),
        phrase(step(Replacements, NextMolecule), Molecule)
    ), NextMolecules).

part_one((Replacements, Molecule), Result) :-
    step(Replacements, [Molecule], NextMolecules),
    length(NextMolecules, Result).

main([File]) :-
    load(File, Input),
    time(part_one(Input, ResultOne)),
    writeln(ResultOne).
