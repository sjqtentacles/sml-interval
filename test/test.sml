structure Tests =
struct
  open Harness
  fun close name (e, a, eps) = check name (Real.abs (e - a) <= eps)

  fun run () =
  let
    val mk = fn (a, b) => Interval.make (a, b)
    val sg = Interval.singleton

    val () = section "basic operations"
    val a = mk (1.0, 2.0)
    val b = mk (3.0, 4.0)
    val s = Interval.add a b
    val () = close "add lo" (4.0, #lo s, 1e~12)
    val () = close "add hi" (6.0, #hi s, 1e~12)

    val () = section "multiply"
    val c = mk (~1.0, 2.0)
    val d = mk (3.0, 4.0)
    val p = Interval.mul c d
    val () = close "mul lo" (~4.0, #lo p, 1e~12)
    val () = close "mul hi" (8.0, #hi p, 1e~12)

    val () = section "width and mid"
    val e = mk (2.0, 6.0)
    val () = close "width [2,6]" (4.0, Interval.width e, 1e~12)
    val () = close "mid [2,6]" (4.0, Interval.mid e, 1e~12)

    val () = section "contains"
    val () = check "contains 3 in [2,6]" (Interval.contains e 3.0)
    val () = check "not contains 7 in [2,6]" (not (Interval.contains e 7.0))
    val () = check "contains lo" (Interval.contains e 2.0)
    val () = check "contains hi" (Interval.contains e 6.0)

    val () = section "sqrt"
    val sq = Interval.sqrt_ (mk (4.0, 9.0))
    val () = check "sqrt lo <= 2" (#lo sq <= 2.0)
    val () = check "sqrt hi >= 3" (#hi sq >= 3.0)
    val () = close "sqrt lo approx 2" (2.0, #lo sq, 1e~12)
    val () = close "sqrt hi approx 3" (3.0, #hi sq, 1e~12)

    val () = section "sub and neg"
    val diff = Interval.sub (mk (5.0, 7.0)) (mk (1.0, 2.0))
    val () = check "sub lo >= 3" (#lo diff >= 3.0 - 1e~13)
    val () = check "sub hi <= 6" (#hi diff <= 6.0 + 1e~13)

    val () = section "hull"
    val h = Interval.hull (mk (1.0, 3.0)) (mk (2.0, 5.0))
    val () = close "hull lo" (1.0, #lo h, 1e~12)
    val () = close "hull hi" (5.0, #hi h, 1e~12)

    val () = section "intersect"
    val oi = Interval.intersect (mk (1.0, 4.0)) (mk (3.0, 6.0))
    val () = check "intersect SOME" (case oi of SOME _ => true | NONE => false)
    val () = (case oi of
                SOME iv => (close "intersect lo" (3.0, #lo iv, 1e~12);
                            close "intersect hi" (4.0, #hi iv, 1e~12))
              | NONE => ())
    val ni = Interval.intersect (mk (1.0, 2.0)) (mk (3.0, 4.0))
    val () = check "intersect NONE" (case ni of NONE => true | SOME _ => false)

    val () = section "divide by zero raises"
    val () = checkRaises "divide by [0,1] raises" (fn () =>
      ignore (Interval.divide (sg 1.0) (mk (~1.0, 1.0))))

    val () = section "exp and ln"
    val ex = Interval.exp_ (mk (0.0, 1.0))
    val () = check "exp_ lo <= 1" (#lo ex <= 1.0)
    val () = check "exp_ hi >= e" (#hi ex >= 2.718281828)
    val lx = Interval.ln_ (mk (1.0, Math.exp 1.0))
    val () = check "ln_ lo <= 0" (#lo lx <= 0.0)
    val () = check "ln_ hi >= 1" (#hi lx >= 1.0)

    val () = section "sin containment"
    (* sin([0, pi/2]) should contain [0, 1] *)
    val sx = Interval.sin_ (mk (0.0, Math.pi / 2.0))
    val () = check "sin lo <= 0" (#lo sx <= 0.0)
    val () = check "sin hi >= 1" (#hi sx >= 1.0)

    val () = section "abs_"
    val av = Interval.abs_ (mk (~3.0, 2.0))
    val () = close "abs_ lo = 0" (0.0, #lo av, 1e~12)
    val () = close "abs_ hi = 3" (3.0, #hi av, 1e~12)

    val () = section "sqr"
    val qv = Interval.sqr (mk (~2.0, 3.0))
    val () = close "sqr lo = 0" (0.0, #lo qv, 1e~12)
    val () = check "sqr hi >= 9" (#hi qv >= 9.0)

    val () = section "interval Newton sqrt(2)"
    fun f  x = Interval.sub (Interval.sqr x) (sg 2.0)
    fun fp x = Interval.mul (sg 2.0) x
    val roots = Interval.intervalNewton {f=f, fPrime=fp, x0=mk(1.0,2.0), tol=1e~8}
    val () = check "Newton finds a root" (not (null roots))
    val () =
      if null roots then ()
      else let val r = hd roots
           in check "root contains sqrt(2)" (Interval.contains r 1.41421356);
              close "root width < 1e~7" (0.0, Interval.width r, 1e~7)
           end

    val () = section "Interval: properties (sml-check, seed 0wx1)"
    val seed : Check.seed = 0wx1

    (* Reals are kept in a modest range so interval arithmetic (mul, sqr,
       etc. elsewhere in this file) can't overflow/underflow, and are always
       shown via a FIXED-DECIMAL formatter (never Real.toString) so MLton and
       Poly/ML render identical counterexamples. *)
    fun fmtR r =
      let val r = if Real.== (r, 0.0) then 0.0 else r  (* normalize ~0.0 *)
      in Real.fmt (StringCvt.FIX (SOME 6)) r end

    val genReal = Check.realRange (~100.0, 100.0)

    (* An arbitrary valid interval: two reals, ordered into (lo, hi). *)
    val genIvl =
      Check.map
        (fn (a, b) => Interval.make (Real.min (a, b), Real.max (a, b)))
        (Check.tuple2 (genReal, genReal))

    fun showIvl (iv : Interval.ivl) = "[" ^ fmtR (#lo iv) ^ "," ^ fmtR (#hi iv) ^ "]"
    fun showIvl2 (a, b) = showIvl a ^ ", " ^ showIvl b

    val eps = 1e~9

    (* make(lo,hi) always contains its own lo and hi bounds. *)
    val () =
      Harness.check "prop: make yields an interval containing its own lo and hi"
        (case Check.quickCheck
                (Check.forAll genIvl showIvl
                   (fn iv => Interval.contains iv (#lo iv)
                             andalso Interval.contains iv (#hi iv))) of
             Check.Passed _ => true
           | Check.Failed _ => false)

    (* Intersecting an interval with itself yields itself. *)
    val () =
      Harness.check "prop: intersecting an interval with itself yields itself"
        (case Check.quickCheck
                (Check.forAll genIvl showIvl
                   (fn iv =>
                      case Interval.intersect iv iv of
                          SOME iv2 => Real.abs (#lo iv2 - #lo iv) <= eps
                                      andalso Real.abs (#hi iv2 - #hi iv) <= eps
                        | NONE => false)) of
             Check.Passed _ => true
           | Check.Failed _ => false)

    (* The hull of an interval with itself yields itself. *)
    val () =
      Harness.check "prop: hull of an interval with itself yields itself"
        (case Check.quickCheck
                (Check.forAll genIvl showIvl
                   (fn iv =>
                      let val h = Interval.hull iv iv
                      in Real.abs (#lo h - #lo iv) <= eps
                         andalso Real.abs (#hi h - #hi iv) <= eps end)) of
             Check.Passed _ => true
           | Check.Failed _ => false)

    (* add matches the naive bound-wise reference: [a.lo+b.lo, a.hi+b.hi]. *)
    val () =
      Harness.check "prop: add matches naive bound-wise addition"
        (case Check.quickCheck
                (Check.forAll (Check.tuple2 (genIvl, genIvl)) showIvl2
                   (fn (a, b) =>
                      let
                        val s = Interval.add a b
                        val naiveLo = #lo a + #lo b
                        val naiveHi = #hi a + #hi b
                      in
                        Real.abs (#lo s - naiveLo) <= eps
                        andalso Real.abs (#hi s - naiveHi) <= eps
                      end)) of
             Check.Passed _ => true
           | Check.Failed _ => false)

    (* neg swaps and negates the bounds: neg [lo,hi] = [-hi,-lo]. *)
    val () =
      Harness.check "prop: neg swaps and negates the bounds"
        (case Check.quickCheck
                (Check.forAll genIvl showIvl
                   (fn iv =>
                      let val n = Interval.neg iv
                      in Real.abs (#lo n - (~ (#hi iv))) <= eps
                         andalso Real.abs (#hi n - (~ (#lo iv))) <= eps end)) of
             Check.Passed _ => true
           | Check.Failed _ => false)

    (* width always equals hi - lo and is never negative. *)
    val () =
      Harness.check "prop: width equals hi - lo and is non-negative"
        (case Check.quickCheck
                (Check.forAll genIvl showIvl
                   (fn iv =>
                      let val w = Interval.width iv
                      in Real.abs (w - (#hi iv - #lo iv)) <= eps
                         andalso w >= 0.0 end)) of
             Check.Passed _ => true
           | Check.Failed _ => false)

  in Harness.run () end
end
