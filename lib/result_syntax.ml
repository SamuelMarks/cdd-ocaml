(** Total monadic and applicative [Result] combinators specialized to [Error.t]. *)

(** Monadic bind operator sequencing fallible computations.
    @param res Input [('a, Error.t) result].
    @param fn Continuation applied when [res] is [Ok v].
    @return Result of [fn v] or the propagated [Error e]. *)
let ( let* ) res fn = Result.bind res fn

(** Functor map operator transforming a successful result value.
    @param res Input [('a, Error.t) result].
    @param fn Pure mapping function applied when [res] is [Ok v].
    @return [Ok (fn v)] or the propagated [Error e]. *)
let ( let+ ) res fn = Result.map fn res

(** Applicative zip operator pairing two independent fallible computations.
    @param r1 First result computation.
    @param r2 Second result computation.
    @return [Ok (v1, v2)] when both succeed, or the first [Error] encountered. *)
let ( and+ ) r1 r2 =
  match r1 with
  | Error e -> Error e
  | Ok v1 -> (
      match r2 with
      | Error e -> Error e
      | Ok v2 -> Ok (v1, v2))

(** Maps a fallible function left-to-right across a list, short-circuiting on the first error.
    @param fn Fallible element transformer.
    @param xs Input list.
    @return [Ok mapped_list] or the first [Error] encountered. *)
let map_list fn xs =
  let rec loop rem acc =
    match rem with
    | [] -> Ok (List.rev acc)
    | hd :: tl -> (
        match fn hd with
        | Error e -> Error e
        | Ok y -> loop tl (y :: acc))
  in
  loop xs []

(** Folds a fallible step function left-to-right across a list.
    @param fn Fallible accumulator step [('acc -> 'a -> ('acc, Error.t) result)].
    @param init Initial accumulator value.
    @param xs Input list.
    @return Final [Ok acc] or the first [Error] encountered. *)
let fold_left_m fn init xs =
  let rec loop acc rem =
    match rem with
    | [] -> Ok acc
    | hd :: tl -> (
        match fn acc hd with
        | Error e -> Error e
        | Ok acc2 -> loop acc2 tl)
  in
  loop init xs

(** Applies a fallible unit-producing action left-to-right across a list.
    @param fn Fallible side-effecting or validating function.
    @param xs Input list.
    @return [Ok ()] when all elements succeed, or the first [Error] encountered. *)
let iter_list fn xs =
  let rec loop rem =
    match rem with
    | [] -> Ok ()
    | hd :: tl -> (
        match fn hd with
        | Error e -> Error e
        | Ok () -> loop tl)
  in
  loop xs
