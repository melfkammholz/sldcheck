?- ancestor(tom, W).
  | ancestor(X1, Y1) :- parent(X1, Y1).
  | {X1 |-> tom, Y1 |-> W}
  ?- parent(tom, W).
    | parent(tom, bob).
    | {W |-> bob}
    ?- true.                                 {W |-> bob}
