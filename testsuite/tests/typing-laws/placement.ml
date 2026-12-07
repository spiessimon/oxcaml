(* TEST
 flags = "-extension laws";
 expect;
*)

(* This test documents in which positions laws may occur. *)
(* Laws may occur in any structure. A law is only accepted if it can be tested
   outside of the file, which [local_module] below cannot, because it refers to
   the local variable [y] (see [export.ml]). *)

let local_module y =
  let module M = struct
    law_? local (x : int) : x = y
  end in
  y
[%%expect {|
Line 3, characters 4-33:
3 |     law_? local (x : int) : x = y
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "local" cannot be exported for testing.
       It refers to the value "y", which a test cannot access.
|}]

let local_open () =
  let open struct
    law_? local_open : 1 = 1
  end in
  ()
[%%expect {|
val local_open : unit -> unit = <fun>
|}]

module type Empty = sig end
let packed () =
  (module struct
    law_? packed : 1 = 1
  end : Empty)
[%%expect {|
module type Empty = sig end
val packed : unit -> (module Empty) = <fun>
|}]

module Open_struct = struct
  open struct
    law_? opened : 1 = 1
  end
end
[%%expect {|
module Open_struct : sig end
|}]

module Include_struct = struct
  include struct
    law_? included : 1 = 0
  end
  law_? included : 1 = 1
end
[%%expect {|
module Include_struct : sig law_? included : (1) = (1) end
|}]

module _ = struct
  law_? anon : 1 = 1
end
[%%expect {|
|}]

module type Typeof_struct = module type of struct
  law_? typeof : 1 = 1
end
[%%expect {|
module type Typeof_struct = sig law_? typeof : (1) = (1) end
|}]

module App_arg = struct
  module F (X : sig end) = struct end
  module R = F (struct law_? in_arg : 1 = 1 end)
end
[%%expect {|
module App_arg :
  sig module F : functor (X : sig end) -> sig end module R : sig end end
|}]

module App_anon_functor =
  (functor (X : sig end) -> struct law_? in_anon_functor : 1 = 1 end)
    (struct end)
[%%expect {|
module App_anon_functor : sig law_? in_anon_functor : (1) = (1) end
|}]
