% https://adventofcode.com/2019/day/4

:- module(aoc2019day4, []).
:- module(aoc2019day4).

digits(Number, Digits) :-
    atom_number(Atom, Number),
    atom_chars(Atom, Chars),
    maplist(atom_number, Chars, Digits).

part_one(Low - High, Result) :-
    aggregate_all(count, (
        between(Low, High, N),
        digits(N, Digits),
        msort(Digits, Digits),
        once(nextto(Digit, Digit, Digits))
    ), Result).

part_two(Low - High, Result) :-
    aggregate_all(count, (
        between(Low, High, N),
        digits(N, Digits),
        msort(Digits, Digits),
        clumped(Digits, Clumps),
        memberchk(_ - 2, Clumps)
    ), Result).

main(Input) :-
    time(part_one(Input, ResultOne)),
    writeln(ResultOne),
    time(part_two(Input, ResultTwo)),
    writeln(ResultTwo).
