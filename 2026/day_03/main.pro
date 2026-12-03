:- dynamic tree/2.
:- initialization(main, main).

lines(Lines) :-
    read_file_to_string("input", Input, []),
    split_string(Input, "\n", "\r", L),
    exclude(==(""), L, Lines).

tree_at(X, Y) :-
    lines(Lines),
    nth0(Y, Lines, Line),
    string_chars(Line, Chars),
    nth0(X, Chars, '#').

load_trees :-
    retractall(tree(_, _)),
    forall(tree_at(X, Y), assertz(tree(X, Y))).

aligned_square(X, Y, D) :-
    tree(X, Y), tree(X2, Y),
    X2 > X, D is X2 - X,
    Y2 is Y + D,
    tree(X, Y2), tree(X2, Y2).

square(X, Y, DX, DY) :-
    tree(X, Y), tree(X2, Y2),
    DX is X2 - X, DX > 0,
    DY is Y2 - Y, DY >= 0,
    X3 is X2 - DY, Y3 is Y2 + DX,
    X4 is X  - DY, Y4 is Y  + DX,
    tree(X3, Y3), tree(X4, Y4).

report(Label, Goal) :-
    get_time(T0),
    aggregate_all(count, Goal, N),
    get_time(T1),
    Ms is round((T1 - T0) * 1000),
    format("(~dms)~t~8|~w: ~d~n", [Ms, Label, N]).

main :-
    load_trees,
    report("Task one", aligned_square(_, _, _)),
    report("Task two", square(_, _, _, _)).
