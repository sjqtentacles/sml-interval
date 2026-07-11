(* demo.sml - interval arithmetic: basic operations, set operations, a
   couple of elementary functions, and the interval-Newton root method.
   Deterministic: fixed-precision real formatting keeps output identical
   under MLton and Poly/ML. *)

structure Iv = Interval

fun fmt r = Real.fmt (StringCvt.FIX (SOME 6)) (if Real.== (r, 0.0) then 0.0 else r)
fun show iv = "[" ^ fmt (#lo iv) ^ ", " ^ fmt (#hi iv) ^ "]"

val () = print "Basic arithmetic:\n"
val a = Iv.make (1.0, 2.0)
val b = Iv.make (3.0, 4.0)
val () = print ("  a = " ^ show a ^ ", b = " ^ show b ^ "\n")
val () = print ("  a + b = " ^ show (Iv.add a b) ^ "\n")
val () = print ("  a * b = " ^ show (Iv.mul a b) ^ "\n")
val () = print ("  width a = " ^ fmt (Iv.width a) ^ ", mid a = " ^ fmt (Iv.mid a) ^ "\n")

val () = print "\nSet operations:\n"
val () = print ("  hull([1,3],[2,5])      = " ^ show (Iv.hull (Iv.make (1.0,3.0)) (Iv.make (2.0,5.0))) ^ "\n")
val () = case Iv.intersect (Iv.make (1.0,4.0)) (Iv.make (3.0,6.0)) of
           SOME iv => print ("  intersect([1,4],[3,6]) = " ^ show iv ^ "\n")
         | NONE => print "  intersect([1,4],[3,6]) = disjoint\n"

val () = print "\nElementary functions:\n"
val () = print ("  sqrt([4,9]) = " ^ show (Iv.sqrt_ (Iv.make (4.0,9.0))) ^ "\n")
val () = print ("  exp([0,1])  = " ^ show (Iv.exp_ (Iv.make (0.0,1.0))) ^ "\n")

val () = print "\nInterval Newton method for sqrt(2):\n"
fun f  x = Iv.sub (Iv.sqr x) (Iv.singleton 2.0)
fun fp x = Iv.mul (Iv.singleton 2.0) x
val roots = Iv.intervalNewton {f = f, fPrime = fp, x0 = Iv.make (1.0, 2.0), tol = 1e~8}
val () = print ("  roots found: " ^ Int.toString (List.length roots) ^ "\n")
val () = List.app (fn r => print ("    " ^ show r ^ " width=" ^ fmt (Iv.width r) ^ "\n")) roots
