(* TEST
 readonly_files = "export_interface.mli";
 setup-ocamlc.byte-build-env;
 flags = "-extension laws";
 module = "export_interface.mli";
 ocamlc.byte;
 flags = "-extension laws -stop-after typing";
 module = "export_interface.ml";
 ocamlc_byte_exit_status = "2";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* Laws are tested against the interface of the unit. *)

type t = int
let f x = x
let to_int (x : t) = x
let hidden x = x
type hidden_t = A

(* The law of the implementation is tested: here, [x] has the type ['a],
   which [f] does not accept outside of this file. *)
law_? general (x : 'a) : f x = x
law_? uses_hidden (x : int) : hidden x = x
law_? hidden_type (x : hidden_t) : f 1 = 1
law_? abstract (x : t) : to_int x = x

module F (X : sig type u end) = struct
  let id x = x
  let local_helper x = x
  law_? id_id (x : X.u) : id (id x) = x
  law_? uses_local (x : X.u) : local_helper x = x
end
