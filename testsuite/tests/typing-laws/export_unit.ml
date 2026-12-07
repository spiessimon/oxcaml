(* TEST
 flags = "-extension laws -dlaws -stop-after typing";
 setup-ocamlc.byte-build-env;
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* Compiling a unit, the items of the unit are referred to through the unit,
   here [Export_unit]. *)

let rev = List.rev
let same_list (xs : int list) ys = xs = ys
law_? rev_rev (xs : int list) : same_list (rev (rev xs)) xs

module Inner = struct
  let twice f x = f (f x)
  law_? twice_rev (xs : int list) : same_list (twice rev xs) xs
end

module Make (Key : sig type t val equal : t -> t -> bool end) = struct
  type 'a t = (Key.t * 'a) list
  let add k v (m : 'a t) : 'a t = (k, v) :: m
  let mem k (m : 'a t) = List.exists (fun (k', _) -> Key.equal k k') m
  law_? mem_add (k : Key.t) (v : 'a) (m : 'a t) : mem k (add k v m)
end

(* A parameter with the name of the unit is named apart from it. *)

type u = int
module Capture (Export_unit : sig type u = string end) = struct
  law_? capture (x : u) : x = x
end
