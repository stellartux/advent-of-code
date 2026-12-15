% https://systemscheck.dev/missions/9

:- module(systemcheckmission9, []).
:- module(systemcheckmission9).
:- use_module([library(clpfd), library(dcg/basics), library(dcg/high_order), library(heaps)]).

nthyx(yx(Y, X), Grid, El) :-
    nth1(Y, Grid, Row),
    nth1(X, Row, El).

load(Filepath, planet(Start, End, Heights)) :-
    once(phrase_from_file(load(HeightMap), Filepath)),
    once(nthyx(Start, HeightMap, 0'^)),
    once(nthyx(End, HeightMap, 0'*)),
    maplist(maplist(parse_height), HeightMap, Heights).

parse_height(0'^, 0) :- !.
parse_height(0'*, 0) :- !.
parse_height(In, Out) :- Out is In - 0'0.

load(HeightMap) --> sequence(line, HeightMap), eos.
line(Row) --> sequence(nonblank, " ", Row), { Row \= [] }, eol.

neighbourhood(yx(Y0, X0), yx(Y, X)) :- succ(Y, Y0), succ(X, X0).
neighbourhood(yx(Y0, X), yx(Y, X)) :- succ(Y, Y0).
neighbourhood(yx(Y0, X0), yx(Y, X)) :- succ(Y, Y0), succ(X0, X).

neighbourhood(yx(Y, X0), yx(Y, X)) :- succ(X, X0).
neighbourhood(yx(Y, X0), yx(Y, X)) :- succ(X0, X).

neighbourhood(yx(Y0, X0), yx(Y, X)) :- succ(Y0, Y), succ(X, X0).
neighbourhood(yx(Y0, X), yx(Y, X)) :- succ(Y0, Y).
neighbourhood(yx(Y0, X0), yx(Y, X)) :- succ(Y0, Y), succ(X0, X).

part_one_load --> load, part_one.

part_one(planet(Start, End, Heights), Result) :-
    list_to_assoc([Start-1], Visited),
    search(End, Heights, [Start], Visited, 0, Result).

next_step(Heights, TimeTaken, Here, There) :-
    nthyx(Here, Heights, HeightHere),
    neighbourhood(Here, There),
    nthyx(There, Heights, HeightThere),
    (   HeightHere >= HeightThere
    ->  TimeTaken = 1
    ;   TimeTaken = 5
    ),
    abs(HeightHere - HeightThere) < 2.

search(End, Heights, Queue0, Visited0, Result0, Result) :-
    (   memberchk(End, Queue0)
    ->  Result = Result0
    ;   findall(There, (
            member(Here, Queue0),
            next_step(Heights, _, Here, There),
            \+ get_assoc(There, Visited0, 1)
        ), Queue1),
        sort(Queue1, Queue),
        foldl([T, V0, V] >> put_assoc(T, V0, 1, V), Queue, Visited0, Visited),
        succ(Result0, Result1),
        search(End, Heights, Queue, Visited, Result1, Result)
    ).

part_two_load --> load, part_two.

part_two(planet(Start, End, Heights), Result) :-
    list_to_assoc([End - 0], Visited),
    empty_heap(Heap0),
    add_to_heap(Heap0, 0, End, Heap),
	search_2(Start, Heights, Heap, Visited, Result).

search_2(End, Heights, Heap0, Visited0, Result) :-
    get_from_heap(Heap0, Time0, Here, Heap1),
    (   Here = End
    ->  Result = Time0
    ;   findall(There - Time1, (
            next_step(Heights, TimeTaken, Here, There),
            Time1 is Time0 + TimeTaken,
            (   get_assoc(There, Visited0, ShortestTime)
            ->  ShortestTime > Time1
            ;   true
            )
        ), Pairs),
        foldl([P - T, H0, H] >> add_to_heap(H0, T, P, H), Pairs, Heap1, Heap),
        foldl([P - T, V0, V] >> put_assoc(P, V0, T, V), Pairs, Visited0, Visited),
        search_2(End, Heights, Heap, Visited, Result)
    ).
