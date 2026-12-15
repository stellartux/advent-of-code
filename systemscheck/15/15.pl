% https://systemscheck.dev/missions/15

:- module(systemcheckmission15, []).
:- module(systemcheckmission15).
:- use_module([library(clpfd), library(dcg/basics), library(dcg/high_order)]).

load(Filepath, (Size, s(Ready, Dormant, Fading, Active))) :-
    (   sub_atom(Filepath, _, _, _, example)
    ->  Size = 36
    ;   Size = 360
    ),
    once(phrase_from_file(load(Input0), Filepath)),
    sort(0, @=<, Input0, Input1),
    findall(yx(Y, X), (
        Max is Size - 1,
        between(0, Max, Y),
        between(0, Max, X)
    ), AllPoints),
    group_pairs_by_key(Input1, Input2),
    pairs_values(Input2, Input3),
    Input3 = [Dormant, Fading, Active],
    ord_union(Input3, NotReady),
    ord_subtract(AllPoints, NotReady, Ready).

load(Input) --> sequence(point, ";", Input), eol, eos.

point(Plankton - yx(Phi, Theta)) -->
    "(", integer(Phi), ", ", integer(Theta), ")->", plankton(Plankton).

plankton(1) --> "dormant".
plankton(2) --> "fading".
plankton(3) --> "active".

torus_neighbours(Size, yx(Y0, X0), yx(Y, X)) :-
    between(-2, 2, YOff),
    between(-2, 2, XOff),
    once(( YOff \== 0 ; XOff \== 0 )),
    Y is (Y0 + YOff) mod Size,
    X is (X0 + XOff) mod Size.

should_activate(Size, Active, YX0) :-
    setof(YX, torus_neighbours(Size, YX0, YX), Neighbours),
    ord_intersect(Active, Neighbours, ActiveNeighbours),
    length(ActiveNeighbours, Count),
    Count >= 3.

step(Size, s(Ready0, Dormant0, Fading0, Active0), s(Ready, Dormant, Fading, Active)) :-
    Fading = Active0,
    Dormant = Fading0,
    sort(Active0, Active1),
    partition(should_activate(Size, Active1), Ready0, Active, Ready1),
    append(Dormant0, Ready1, Ready).

each_step(Size, S0, S) :-
    step(Size, S0, S1),
    ( S = S1 ; each_step(Size, S1, S) ).

part_one_load --> load, part_one.
part_one((Size, Input), Result) :-
    call_nth(each_step(Size, Input, s(_, _, Fading, Active)), 10),
    length(Fading, FadingCount),
    length(Active, ActiveCount),
    plus(FadingCount, ActiveCount, Result).
