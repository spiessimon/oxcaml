(* TEST
 flags = "-extension laws";
 expect;
*)

(* The type variables of the parameter annotations of a law stay polymorphic:
   neither weak type variables, type constraints, nor row variables (of open
   object, polymorphic variant, or class types) may instantiate them. Laws whose
   parameter types are instantiated are rejected when they are prepared for
   testing (see [export.ml]). *)

module Weak = struct
  let r = ref []
  let get (_ : int) = !r
  law_? weak (x : 'a list) : get 0 = x
  law_? weak_instantiated (x : int list) : get 0 = x
end
[%%expect {|
Line 4, characters 2-38:
4 |   law_? weak (x : 'a list) : get 0 = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "weak" cannot be exported for testing.
       It would be exported as the law:
         law_? weak (x : 'a list) : Stdlib.(=) (Weak.get 0) x
       Tests use the parameter types verbatim to instantiate the parameters.
       However, the clauses of the exported law specialize these types during
       type checking. It becomes:
         law_? weak (x : int list) : (Weak.get (0)) = x
Hint: Annotate the parameters with the specialized types.
|}]

let weak_id = List.hd [fun x -> x]
law_? weak_variable (x : 'a) : weak_id x = x
[%%expect {|
val weak_id : '_weak1 -> '_weak1 = <fun>
Line 2, characters 0-44:
2 | law_? weak_variable (x : 'a) : weak_id x = x
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "weak_variable" cannot be exported for testing.
       The type "'_a" of its parameter "x"
       contains the non-generalizable type variable(s) "'_a".
|}]

type 'a constrained = 'a constraint 'a = int
law_? constrained (x : 'a constrained) (y : 'a) : x = y
[%%expect {|
type 'a constrained = 'a constraint 'a = int
law_? constrained (x : int constrained) (y : int) : x = y
|}]

type 'a constrained_list = 'a constraint 'a = 'b list
let use_int_list (_ : int list) = 0
law_? constraint_variable (x : 'a constrained_list) : use_int_list x = 0
[%%expect {|
type 'a constrained_list = 'a constraint 'a = 'b list
val use_int_list : int list -> int = <fun>
Line 3, characters 0-72:
3 | law_? constraint_variable (x : 'a constrained_list) : use_int_list x = 0
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "constraint_variable" cannot be exported for testing.
       It would be exported as the law:
         law_? constraint_variable (x : 'a constrained_list) :
           Stdlib.(=) (use_int_list x) 0
       Tests use the parameter types verbatim to instantiate the parameters.
       However, the clauses of the exported law specialize these types during
       type checking. It becomes:
         law_? constraint_variable (x : int list constrained_list) :
           (use_int_list x) = (0)
Hint: Annotate the parameters with the specialized types.
|}]

let use_obj (_ : < m : int; n : int >) = 1
law_? object_row (o : < m : int; .. >) : use_obj o = 1
[%%expect {|
val use_obj : < m : int; n : int > -> int = <fun>
Line 2, characters 0-54:
2 | law_? object_row (o : < m : int; .. >) : use_obj o = 1
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "object_row" cannot be exported for testing.
       It would be exported as the law:
         law_? object_row (o : < m: int   ;.. > ) : Stdlib.(=) (use_obj o) 1
       Tests use the parameter types verbatim to instantiate the parameters.
       However, the clauses of the exported law specialize these types during
       type checking. It becomes:
         law_? object_row (o : < m : int; n : int >) : (use_obj o) = (1)
Hint: Annotate the parameters with the specialized types.
|}]

let use_open_obj (_ : < m : int; .. >) = true
law_? object_row_open (o : < m : int; .. >) : use_open_obj o
[%%expect {|
val use_open_obj : < m : int; .. > -> bool = <fun>
law_? object_row_open (o : < m : int; .. >) : use_open_obj o
|}]

law_? object_row_alias (o : < m : int; .. > as 'a) : use_obj o = 1
[%%expect {|
Line 1, characters 0-66:
1 | law_? object_row_alias (o : < m : int; .. > as 'a) : use_obj o = 1
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "object_row_alias" cannot be exported for testing.
       It would be exported as the law:
         law_? object_row_alias (o : < m: int   ;.. >  as 'a) :
           Stdlib.(=) (use_obj o) 1
       Tests use the parameter types verbatim to instantiate the parameters.
       However, the clauses of the exported law specialize these types during
       type checking. It becomes:
         law_? object_row_alias (o : < m : int; n : int >) :
           (use_obj o) = (1)
Hint: Annotate the parameters with the specialized types.
|}]

let use_variant (_ : [ `A | `B ]) = 1
law_? variant_row (v : [> `A ]) : use_variant v = 1
[%%expect {|
val use_variant : [ `A | `B ] -> int = <fun>
Line 2, characters 0-51:
2 | law_? variant_row (v : [> `A ]) : use_variant v = 1
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "variant_row" cannot be exported for testing.
       It would be exported as the law:
         law_? variant_row (v : [> `A ]) : Stdlib.(=) (use_variant v) 1
       Tests use the parameter types verbatim to instantiate the parameters.
       However, the clauses of the exported law specialize these types during
       type checking. It becomes:
         law_? variant_row (v : [ `A | `B ]) : (use_variant v) = (1)
Hint: Annotate the parameters with the specialized types.
|}]

let use_open_variant (_ : [> `A ]) = true
law_? variant_row_open (v : [> `A ]) : use_open_variant v
[%%expect {|
val use_open_variant : [> `A ] -> bool = <fun>
law_? variant_row_open (v : [> `A ]) : use_open_variant v
|}]

law_? variant_upper (v : [< `A | `B ]) : 1 = 1
[%%expect {|
law_? variant_upper (v : [< `A | `B ]) : (1) = (1)
|}]

type 'a open_v = [> `A ] as 'a
law_? aliased_variant_row (v : 'a open_v) : use_variant v = 1
[%%expect {|
type 'a open_v = 'a constraint 'a = [> `A ]
Line 2, characters 0-61:
2 | law_? aliased_variant_row (v : 'a open_v) : use_variant v = 1
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "aliased_variant_row" cannot be exported for testing.
       It would be exported as the law:
         law_? aliased_variant_row (v : 'a open_v) :
           Stdlib.(=) (use_variant v) 1
       Tests use the parameter types verbatim to instantiate the parameters.
       However, the clauses of the exported law specialize these types during
       type checking. It becomes:
         law_? aliased_variant_row (v : [ `A | `B ] open_v) :
           (use_variant v) = (1)
Hint: Annotate the parameters with the specialized types.
|}]

law_? clause_open_variant (v : 'a) : use_open_variant v
[%%expect {|
Line 1, characters 0-55:
1 | law_? clause_open_variant (v : 'a) : use_open_variant v
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "clause_open_variant" cannot be exported for testing.
       It would be exported as the law:
         law_? clause_open_variant (v : 'a) : use_open_variant v
       Tests use the parameter types verbatim to instantiate the parameters.
       However, the clauses of the exported law specialize these types during
       type checking. It becomes:
         law_? clause_open_variant (v : [> `A ]) : use_open_variant v
Hint: Annotate the parameters with the specialized types.
|}]

class c = object method m = 1 end
let use_c (_ : c) = true
law_? class_row (o : #c) : 1 = 1
[%%expect {|
class c : object method m : int end
val use_c : c -> bool = <fun>
law_? class_row (o : #c) : (1) = (1)
|}]

law_? class_row_closed (o : #c) : use_c o
[%%expect {|
Line 1, characters 0-41:
1 | law_? class_row_closed (o : #c) : use_c o
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "class_row_closed" cannot be exported for testing.
       It would be exported as the law:
         law_? class_row_closed (o :  #c) : use_c o
       Tests use the parameter types verbatim to instantiate the parameters.
       However, the clauses of the exported law specialize these types during
       type checking. It becomes:
         law_? class_row_closed (o : c) : use_c o
Hint: Annotate the parameters with the specialized types.
|}]

law_? closed_obj (o : < m : int >) : 1 = 1
law_? closed_poly_method (o : < m : 'a. 'a -> 'a >) : 1 = 1
law_? exact_variant (v : [ `A | `B ]) : 1 = 1
law_? float64_param (x : ('a : float64)) : 1 = 1
[%%expect {|
law_? closed_obj (o : < m : int >) : (1) = (1)
law_? closed_poly_method (o : < m : 'a. 'a -> 'a >) : (1) = (1)
law_? exact_variant (v : [ `A | `B ]) : (1) = (1)
law_? float64_param (x : ('a : float64)) : (1) = (1)
|}]
