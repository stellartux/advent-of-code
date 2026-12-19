#!/usr/bin/env swipl
% usage: swipl 16.pl FILENAME
% https://adventofcode.com/2015/day/16

:- module(aoc2015day16, []).
:- module(aoc2015day16).
:- initialization(main, main).
:- use_module([library(clpfd), library(dcg/basics), library(dcg/high_order)]).

load(Filename, Input) :- once(phrase_from_file(load(Input), Filename)).

load(Sues) --> sequence(sue, Sues), eol, eos.
sue(Compounds) -->
    "Sue ", integer(_), ": ", sequence(compound, ", ", Compounds0), eol,
    { keysort(Compounds0, Compounds) }.

compound(Name - Value) --> compound_name(Name), ": ", integer(Value).
compound_name(Name)    --> string_without(":", Name0), { atom_codes(Name, Name0) }.

part_one --> solve([
    akitas-0,
    cars-2,
    cats-7,
    children-3,
    goldfish-5,
    perfumes-1,
    pomeranians-3,
    samoyeds-2,
    trees-3,
    vizslas-0
]).

part_two(Sues, Result) :-
    RealSue = [
        akitas-0,
        cars-2,
        cats-Cats,
        children-3,
        goldfish-Goldfish,
        perfumes-1,
        pomeranians-Pomeranians,
        samoyeds-2,
        trees-Trees,
        vizslas-0
    ],
    Cats #> 7,
    Pomeranians #< 3,
    Goldfish #< 5,
    Trees #> 3,
    solve(RealSue, Sues, Result).

solve(RealSue, Sues, Result) :-
    once((
        nth1(Result, Sues, Sue),
        forall(member(Pair, Sue), memberchk(Pair, RealSue))
    )).

main([File]) :-
    load(File, Input),
    time(part_one(Input, ResultOne)),
    writeln(ResultOne),
    time(part_two(Input, ResultTwo)),
    writeln(ResultTwo).
