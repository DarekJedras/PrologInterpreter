module BTRefMonad (S : sig type t end) : (sig
  type 'a t
  type value
  type int_ref = int
  val new_ref : value option -> int_ref t
  val get : int_ref -> value option t
  val set : int_ref -> value -> unit t
  val fail : 'a t
  val flip : bool t
  val return : 'a -> 'a t
  val bind : 'a t -> ('a -> 'b t) -> 'b t
  val run : 'a t -> 'a Seq.t
end with type value = S.t) = struct
  module M = Map.Make(Int)

  type value = S.t
  type 'a t = value option M.t -> ( 'a * value option M.t ) Seq.t
  type int_ref = int

  let new_ref v = fun s ->
    let r = M.cardinal s in
    Seq.return ( r, M.add r v s )

  let get r = fun s -> Seq.return ( M.find r s, s )
  let set r v = fun s -> Seq.return ( (), M.add r (Some v) s )

  let flip = fun s -> List.to_seq [(true, s); (false, s)]
  let fail = fun _ -> Seq.empty

  let return x = fun s -> Seq.return (x, s)
  let bind m f = fun s ->
    let paths = m s in
    Seq.flat_map (fun (a, s) -> f a s) paths

  let run m =
    Seq.map (fun (v, _) -> v) (m M.empty)
end