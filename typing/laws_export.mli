(******************************************************************************
 *                                  OxCaml                                    *
 *                          Simon Spies, Jane Street                          *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

(** The laws of an implementation that are tested.

    Every law that is written in a structure of an implementation is tested,
    wherever the structure occurs (e.g., also in [open struct ... end] or in
    [module type of struct ... end]). A law in an applicative functor is tested
    once, under a choice of the parameters of the functor.

    The laws are tested outside of the unit, against its interface. Thus, a law
    may only refer to what can be referred to from outside: the items that the
    interface of the unit exports, the parameters and the results of the
    enclosing applicative functors, and global modules. At the end of type
    checking an implementation, [export] checks that this is the case for every
    law and turns the laws into {!Laws_data}. *)

(** Where the laws are tested from. *)
type root =
  | Unit of
      { name : string;
        signature : Types.signature
      }
      (** An implementation of the unit [name] with the interface [signature]:
          its items are referred to through the unit. *)
  | Toplevel of { signature : Types.signature }
      (** A toplevel phrase with the signature [signature]: its items and the
          items of the earlier phrases are referred to by their names. *)

(** [export ~initial_env root str] returns the laws of the structure [str] and
    an error for every law that cannot be tested. [initial_env] is the
    environment in which [str] was type checked. *)
val export :
  initial_env:Env.t -> root -> Typedtree.structure -> Laws_data.t * exn list

type error

exception Error of Location.t * Env.t * error
