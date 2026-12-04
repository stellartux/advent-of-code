#!/usr/bin/env swipl
% usage: swipl 4.pl FILENAME
% https://adventofcode.com/2026/day/4

:- module(aoc2026day4, []).
:- module(aoc2026day4).
:- initialization(main, main).
:- use_module([library(clpfd), library(dcg/basics), library(dcg/high_order)]).

load(Filename, Input) :- once(phrase_from_file(load(Input), Filename)).

load(Barcodes)    --> sequence(barcode, Barcodes), eol, eos.
barcode(Barcode)  --> sequence(barcode_letter, Barcode), { Barcode \= [] }, eol.
barcode_letter(r) --> "r".
barcode_letter(o) --> "o".
barcode_letter(y) --> "y".
barcode_letter(g) --> "g".
barcode_letter(b) --> "b".
barcode_letter(v) --> "v".
barcode_letter(_) --> "?".

input_length(Barcode, PrefixLength) :-
    length(Barcode, BarcodeLength),
    between(1, BarcodeLength, PrefixLength),
    length(Prefix, PrefixLength),
    append(Prefix, Loop, Loop),
    prefix(Barcode, Loop),
    !.

part_one(Barcodes, Result) :-
    aggregate_all(sum(Length), (
        member(Barcode, Barcodes),
        input_length(Barcode, Length)
    ), Result).

part_two --> flatten, input_length.

main([File]) :-
    load(File, Input),
    time(part_one(Input, ResultOne)),
    writeln(ResultOne),
    time(part_two(Input, ResultTwo)),
    writeln(ResultTwo).
