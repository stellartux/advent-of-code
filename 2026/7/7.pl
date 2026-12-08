#!/usr/bin/env swipl
% usage: swipl 7.pl FILENAME
% https://adventofcode.com/2026/day/7

:- module(aoc2026day7, []).
:- module(aoc2026day7).
:- initialization(main, main).
:- use_module([library(clpfd), library(dcg/basics), library(dcg/high_order)]).

load(Filename, Input) :- once(phrase_from_file(load(Input), Filename)).

load(Result) --> sequence(line, Result), eol, eos.

line(is_at(Name, yx(Y, X))) -->
    name(Name), " is at ", integer(X), ",", integer(Y), eol.

line(is_from(Here, There, yx(Y, X))) -->
    name(Here), " is ", integer(X), ",", integer(Y), " from ", name(There), eol.

line(is_between(Here, There1, There2)) -->
    name(Here), " is between ", name(There1), " and ", name(There2), eol.

name(Name) --> nonblanks(Name0), { atom_string(Name, Name0) }.

names(Commands, Names) :-
    findall(Name, (
        member(Command, Commands),
        arg(_, Command, Name),
        atom(Name)
    ), Names0),
    sort(Names0, Names).

is_at(Name, YX, Assoc) :-
    get_assoc(Name, Assoc, YX).

is_from(Here, There, yx(YDist, XDist), Assoc) :-
    get_assoc(Here, Assoc, yx(HereY, HereX)),
    get_assoc(There, Assoc, yx(ThereY, ThereX)),
    ThereX + XDist #= HereX,
    ThereY + YDist #= HereY.

is_between(Here, There1, There2, Assoc) :-
    get_assoc(Here, Assoc, yx(HereY, HereX)),
    get_assoc(There1, Assoc, yx(There1Y, There1X)),
    get_assoc(There2, Assoc, yx(There2Y, There2X)),
    HereX #= There1X + (There2X - There1X) div 2,
    HereY #= There1Y + (There2Y - There1Y) div 2.

apply_constraints(Commands, Assoc) :-
    names(Commands, Names),
    pairs_keys_values(Pairs, Names, Points),
    maplist([yx(Y, X)] >> (X in 0..1000000, Y in 0..1000000), Points),
    ord_list_to_assoc(Pairs, Assoc),
    maplist({ Assoc } / [Command] >> call(Command, Assoc), Commands).

part_one_load --> load, part_one.

part_one(Commands, Result) :-
    apply_constraints(Commands, Assoc),
    get_assoc('SHOVEL', Assoc, yx(Y, X)),
    format(atom(Result), '~d,~d', [X, Y]).

main([File]) :-
    load(File, Input),
    part_one(Input, ResultOne),
    writeln(ResultOne).
