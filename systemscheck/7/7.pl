% https://systemscheck.dev/missions/7

:- module(systemcheckmission7, []).
:- module(systemcheckmission7).
:- use_module([library(clpfd), library(dcg/basics), library(dcg/high_order)]).

load(Filepath, Input) :- once(phrase_from_file(load(Input), Filepath)).

load(Input) --> sequence(line, Input), eos.

line(relay(ID, Loads, PowerIn, PowerOut)) -->
    integer(ID), "|",
    sequence(relay_load, Loads), " ",
    integer(PowerIn), " ",
    integer(PowerOut), eol.

relay_load(Load) --> { length(Load0, 3) }, nonblanks(Load0), { atom_string(Load, Load0) }.

part_one_load --> load, part_one.

part_one(Input, Result) :-
    aggregate_all(sum(Efficiency), (
        member(relay(_, _, PowerIn, PowerOut), Input),
        Efficiency is floor(100 * PowerOut / PowerIn),
        Efficiency < 97
    ), Result).

part_two_load --> load, part_two.

part_two(Input, Result) :-
    aggregate_all(max(TotalEfficiency), (
        group_by(Load, Efficiency, (
            member(relay(_, Loads, PowerIn, PowerOut), Input),
            Efficiency is floor(100 * PowerOut / PowerIn),
            Efficiency < 97,
            member(Load, Loads)
        ), Efficiencies),
        sum_list(Efficiencies, TotalEfficiency)
    ), Result).
