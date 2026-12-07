type t
val f : int -> int
val to_int : t -> int
module F (X : sig type u end) : sig val id : X.u -> X.u end
