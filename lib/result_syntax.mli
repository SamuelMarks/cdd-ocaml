(** Total monadic and applicative [Result] combinators specialized to [Error.t]. *)

(** Monadic bind operator sequencing fallible computations.
    @param res Input [('a, Error.t) result].
    @param fn Continuation applied when [res] is [Ok v].
    @return Result of [fn v] or the propagated [Error e]. *)
val ( let* ) : ('a, Error.t) result -> ('a -> ('b, Error.t) result) -> ('b, Error.t) result

(** Functor map operator transforming a successful result value.
    @param res Input [('a, Error.t) result].
    @param fn Pure mapping function applied when [res] is [Ok v].
    @return [Ok (fn v)] or the propagated [Error e]. *)
val ( let+ ) : ('a, Error.t) result -> ('a -> 'b) -> ('b, Error.t) result

(** Applicative zip operator pairing two independent fallible computations.
    @param r1 First result computation.
    @param r2 Second result computation.
    @return [Ok (v1, v2)] when both succeed, or the first [Error] encountered. *)
val ( and+ ) :
  ('a, Error.t) result -> ('b, Error.t) result -> ('a * 'b, Error.t) result

(** Maps a fallible function left-to-right across a list, short-circuiting on the first error.
    @param fn Fallible element transformer.
    @param xs Input list.
    @return [Ok mapped_list] or the first [Error] encountered. *)
val map_list : ('a -> ('b, Error.t) result) -> 'a list -> ('b list, Error.t) result

(** Folds a fallible step function left-to-right across a list.
    @param fn Fallible accumulator step [('acc -> 'a -> ('acc, Error.t) result)].
    @param init Initial accumulator value.
    @param xs Input list.
    @return Final [Ok acc] or the first [Error] encountered. *)
val fold_left_m :
  ('acc -> 'a -> ('acc, Error.t) result) ->
  'acc ->
  'a list ->
  ('acc, Error.t) result

(** Applies a fallible unit-producing action left-to-right across a list.
    @param fn Fallible side-effecting or validating function.
    @param xs Input list.
    @return [Ok ()] when all elements succeed, or the first [Error] encountered. *)
val iter_list : ('a -> (unit, Error.t) result) -> 'a list -> (unit, Error.t) result
