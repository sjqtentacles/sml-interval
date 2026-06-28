signature INTERVAL =
sig
  type ivl = { lo : real, hi : real }

  exception Divide  (* division by interval containing 0 *)

  val make      : real * real -> ivl   (* raises Fail if lo > hi *)
  val singleton : real -> ivl
  val width     : ivl -> real
  val mid       : ivl -> real
  val contains  : ivl -> real -> bool

  (* Set operations *)
  val hull      : ivl -> ivl -> ivl          (* smallest interval containing both *)
  val intersect : ivl -> ivl -> ivl option   (* NONE if disjoint *)

  (* Arithmetic *)
  val add    : ivl -> ivl -> ivl
  val sub    : ivl -> ivl -> ivl
  val mul    : ivl -> ivl -> ivl
  val divide : ivl -> ivl -> ivl   (* raises Divide if rhs contains 0 *)
  val neg    : ivl -> ivl
  val abs_   : ivl -> ivl   (* non-negative interval covering |x| *)
  val sqr    : ivl -> ivl   (* x^2: careful around 0 *)
  val sqrt_  : ivl -> ivl   (* requires lo >= 0 *)

  (* Elementary functions (conservative outward-rounded enclosures) *)
  val exp_   : ivl -> ivl
  val ln_    : ivl -> ivl   (* requires lo > 0 *)
  val sin_   : ivl -> ivl
  val cos_   : ivl -> ivl

  (* Interval Newton method for root enclosure.
     f: function, fPrime: derivative, x0: initial interval.
     Returns list of sub-intervals each containing a root, narrowed to given tolerance. *)
  val intervalNewton : {f: ivl -> ivl, fPrime: ivl -> ivl, x0: ivl, tol: real}
    -> ivl list
end
