% https://systemscheck.dev/missions/11

:- module(systemcheckmission11, []).
:- module(systemcheckmission11).
:- use_module([library(clpfd), library(dcg/basics), library(dcg/high_order)]).

load(Filepath, Input) :- once(phrase_from_file(load(Input), Filepath)).

load(Input) --> sequence(hexcode, " ", Input), eol, eos.

hexcode(N) --> { N #= H * 16 + L }, xdigits([H, L]).

part_one_load --> load, part_one.

part_one(Input, Result) :- decompressed_length_1(Input, 0, Result).

decompressed_length_1([0xff, _, Length | Rest], Result0, Result) =>
    Result1 #= Result0 + Length,
    decompressed_length_1(Rest, Result1, Result).

decompressed_length_1([_ | Rest], Result0, Result) =>
    succ(Result0, Result1),
    decompressed_length_1(Rest, Result1, Result).

decompressed_length_1([], Result0, Result) =>
    Result0 = Result.

part_two_load --> load, part_two.

part_two(Input, Result) :-
    length(Input, Length),
    empty_assoc(Cache0),
    decompressed_length_2(Input, Cache0, _, 1, Length, 0, Result).

decompressed_length_2(_, Cache0, Cache, N0, N, Result0, Result), N0 > N =>
    Cache0 = Cache,
    Result0 = Result.

decompressed_length_2(Input, Cache0, Cache, N0, Limit, Result0, Result) =>
    succ(N0, N1),
    succ(N1, N2),
    nth1(N0, Input, Code),
    (   Code == 0xff
    ->  nth1(N2, Input, Length),
        succ(N2, N),
        Cache0 = Cache2
    ;   Code == 0xfe
    ->  (   get_assoc(N0, Cache0, Length)
        ->  Cache0 = Cache2
        ;   nth1(N1, Input, Offset),
            nth1(N2, Input, Length0),
            Start is N0 - Offset,
            End is Start + Length0 - 1,
            decompressed_length_2(Input, Cache0, Cache1, Start, End, 0, Length),
            put_assoc(N0, Cache1, Length, Cache2)
        ),
        succ(N2, N)
    ;   Length = 1,
        Cache0 = Cache2,
        N = N1
    ),
    Result1 is Result0 + Length,
    decompressed_length_2(Input, Cache2, Cache, N, Limit, Result1, Result).
