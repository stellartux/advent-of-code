#!/usr/bin/env swipl
% usage: swipl 5.pl FILENAME
% https://adventofcode.com/2026/day/5

:- module(aoc2026day5, []).
:- module(aoc2026day5).
:- initialization(main, main).
:- use_module([library(dcg/basics), library(dcg/high_order)]).

load(Filename, Input) :- once(phrase_from_file(load(Input), Filename)).

load(Result) --> sequence(button, " ", Result), eol, eos.
button(Button) --> "[", button_(Button), "]".
button_(push(A)) --> integer(A).
button_(multiply(A)) --> "*", integer(A).
button_(divide(A)) --> "/", integer(A).
button_(mapdigit(A, B)) --> integer(A), "->", integer(B).
button_(oct) --> "oct".
button_(bksp) --> "bksp".

evaluate(Combination) --> foldl(call, Combination).

push(A, R0, R) :- R is R0 * 10 + A, R < 10000.

multiply(A, R0, R) :- R is R0 * A, R < 10000.

divide(A, R0, R) :- R is R0 div A.

mapdigit(A, B, R0, R) :-
    number_digits(R0, Ds0),
    maplist({A,B}/[D0, D] >> (D0 == A -> D = B ; D = D0), Ds0, Ds),
    number_digits(R, Ds).

oct(R0, R) :-
    format(atom(R1), '~8r', [R0]),
    atom_number(R1, R),
    R < 10000.

bksp(R0, R) :- R is R0 div 10.

number_digits(Number, Digits) :-
    when((ground(Atom) ; ground(Number)), atom_number(Atom, Number)),
    when((ground(Atom) ; ground(CharList)), atom_chars(Atom, CharList)),
    maplist(atom_number, CharList, Digits).

each_combination(List, [Value | Tail]) :-
    (   member(Value, List), Tail = []
    ;   member(Value, List), each_combination(List, Tail)
    ).

part_one(Input, Result) :-
    aggregate_all(sum(Value), Value, (
        between(1, 3, Length),
        length(Combination, Length),
        each_combination(Input, Combination),
        evaluate(Combination, 0, Value)
    ), Result).

step(Input, Seen0, Values0, Values) :-
    findall(Value, (
        member(Value0, Values0),
        member(Command, Input),
        call(Command, Value0, Value),
        \+ ord_memberchk(Value, Seen0)
    ), Values1),
    sort(Values1, Values2),
    ord_subtract(Values2, Values0, Values3),
    (   Values3 == []
    ->  Values = []
    ;   Values = Values3
    ;   ord_union(Values3, Seen0, Seen),
        step(Input, Seen, Values3, Values)
    ).

part_two(Input, Result) :-
    aggregate_all(sum(Subtotal), (
        step(Input, [0], [0], Values),
        sum_list(Values, Subtotal)
    ), Result).

main([File]) :-
    load(File, Input),
    time(part_one(Input, ResultOne)),
    writeln(ResultOne),
    time(part_two(Input, ResultTwo)),
    writeln(ResultTwo).
