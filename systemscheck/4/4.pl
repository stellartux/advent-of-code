% https://systemscheck.dev/missions/4

:- module(systemcheckmission4, []).
:- module(systemcheckmission4).
:- use_module([library(clpfd), library(dcg/basics), library(dcg/high_order)]).

load(Filepath, Input) :- once(phrase_from_file(load(Input), Filepath)).

load(Input) --> sequence(line, Input), eos.

line(logline(Message, Checksum)) -->
    message(Message), integer(Checksum), eol.

message(message(DroidID, ZoneID, Instructions)) -->
    integer(DroidID), ":", integer(ZoneID), "|",
    string_without("|", Instructions), "|".

checksum(Message, Checksum) :-
    once(phrase(message(Message), [Code | Codes])),
    foldl([C0, C1, C] >> (C is C0 xor C1), Codes, Code, Checksum).

valid_node(logline(Message, Checksum)) :- checksum(Message, Checksum).

part_one_load --> load, part_one.

part_one -->
    exclude(valid_node),
    maplist(arg(2)),
    sum_list.

part_two_load --> load, part_two.

groups_of(_, [], []) :- !.
groups_of(N, List, [Group | Groups]) :-
    length(Group, N),
    append(Group, List0, List),
    groups_of(N, List0, Groups).

part_two -->
	exclude(valid_node),
    maplist(arg(1)),
    maplist(arg(3)),
    flatten,
    groups_of(2),
    msort,
    clumped,
    pairs_values,
    sort(0, @>=),
    part_two_.

part_two_([First, Second | _], Result) :- Result is First * Second.
