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

    val () = close "mid of large endpoints"
      (1.3, Interval.mid (mk (1e308, 1.6e308)) / 1e308, 1e~12)
    val () = close "mid of large negative endpoints"
      (~1.3, Interval.mid (mk (~1.6e308, ~1e308)) / 1e308, 1e~12)
    val () = check "mid of an unbounded interval is infinite"
      (Interval.mid (mk (0.0, Real.posInf)) > Real.maxFinite)

    val () = section "make rejects NaN"
    val nan = Real.posInf - Real.posInf
    fun makeFails p = (ignore (mk p); false) handle Fail _ => true
    val () = check "NaN lo" (makeFails (nan, 1.0))
    val () = check "NaN hi" (makeFails (1.0, nan))
    val () = check "NaN both" (makeFails (nan, nan))
    val () = check "lo > hi" (makeFails (2.0, 1.0))
    val () = check "infinite endpoints are accepted"
      (not (makeFails (Real.negInf, Real.posInf)))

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

    val () = section "cos_"
    val c1 = Interval.cos_ (sg 1.0)
    val () = check "cos_ 1 contains cos 1" (Interval.contains c1 0.5403023058681398)
    val () = close "cos_ 1 is tight" (0.0, Interval.width c1, 1e~12)
    val () = check "cos_ 0 contains 1" (Interval.contains (Interval.cos_ (sg 0.0)) 1.0)
    val c34 = Interval.cos_ (mk (3.0, 4.0))
    val () = check "cos_ [3,4] reaches the trough" (#lo c34 <= ~1.0)
    val () = close "cos_ [3,4] hi = cos 4" (Math.cos 4.0, #hi c34, 1e~12)
    val () = check "cos_ [-1,1] reaches the peak" (#hi (Interval.cos_ (mk (~1.0, 1.0))) >= 1.0)
    (* every sampled point of every interval lies in its enclosure *)
    fun encloses (g, gi) =
      List.all
        (fn i =>
           let
             val lo = real i * 0.37 - 11.0
             val w = real (i mod 9) * 0.8
             val e = gi (mk (lo, lo + w))
           in
             List.all (fn j => Interval.contains e (g (lo + w * real j / 16.0)))
                      (List.tabulate (17, fn j => j))
           end)
        (List.tabulate (60, fn i => i))
    val () = check "sin_ encloses sampled values" (encloses (Math.sin, Interval.sin_))
    val () = check "cos_ encloses sampled values" (encloses (Math.cos, Interval.cos_))

    val () = section "sin_ and cos_ of huge and infinite arguments"
    fun unit (v : Interval.ivl) = #lo v >= ~1.0 - 1e~12 andalso #hi v <= 1.0 + 1e~12
    val big = mk (2e10, 2e10 + 1.0)
    val () = check "sin_ past 2^31 periods" (unit (Interval.sin_ big))
    val () = check "sin_ past 2^31 periods contains the midpoint"
                   (Interval.contains (Interval.sin_ big) (Math.sin (2e10 + 0.5)))
    val () = check "cos_ past 2^31 periods contains the midpoint"
                   (Interval.contains (Interval.cos_ big) (Math.cos (2e10 + 0.5)))
    val () = check "sin_ -2e10" (unit (Interval.sin_ (mk (~2e10, ~2e10 + 1.0))))
    val () = check "sin_ 1e300" (unit (Interval.sin_ (sg 1e300)))
    fun whole (v : Interval.ivl) = #lo v <= ~1.0 andalso #hi v >= 1.0
    val () = check "sin_ [inf,inf]" (whole (Interval.sin_ (mk (Real.posInf, Real.posInf))))
    val () = check "cos_ [-inf,0]" (whole (Interval.cos_ (mk (Real.negInf, 0.0))))

    val () = section "lower bounds of sqr, sqrt_ and exp_"
    (* 1.3 * 1.3 rounds up, so the bound has to be below the product *)
    val () = check "sqr 1.3 lo is below the rounded product"
                   (#lo (Interval.sqr (sg 1.3)) < 1.3 * 1.3)
    val () = check "sqr -1.3 lo is below the rounded product"
                   (#lo (Interval.sqr (sg ~1.3)) < 1.3 * 1.3)
    val () = close "sqr 1.3 is tight" (1.69, #lo (Interval.sqr (sg 1.3)), 1e~12)
    val () = check "sqr [0,1] lo = 0" (Real.== (#lo (Interval.sqr (mk (0.0, 1.0))), 0.0))
    val () = check "sqrt_ [0,1] lo = 0" (Real.== (#lo (Interval.sqrt_ (mk (0.0, 1.0))), 0.0))
    val ss = Interval.sqrt_ (Interval.sqrt_ (mk (0.0, 1.0)))
    val () = check "sqrt_ of sqrt_ [0,1]" (#lo ss <= 0.0 andalso #hi ss >= 1.0)
    val le = Interval.ln_ (Interval.exp_ (mk (~700.0, 0.0)))
    val () = check "ln_ of exp_ [-700,0] encloses it"
                   (#lo le <= ~700.0 andalso #hi le >= 0.0)
    val () = close "ln_ of exp_ [-700,0] is tight" (~700.0, #lo le, 1e~9)
    val () = check "exp_ -800 lo = 0" (Real.== (#lo (Interval.exp_ (sg ~800.0)), 0.0))

    val () = section "interval Newton: roots only, and termination"
    fun linear x = Interval.sub x (sg 5.0)
    fun solve (f, fPrime, x0, tol) =
      Interval.intervalNewton { f = f, fPrime = fPrime, x0 = x0, tol = tol }
    val one = fn (_ : Interval.ivl) => sg 1.0
    val () = check "narrow x0 without a root"
                   (null (solve (linear, one, mk (0.0, 1e~12), 1e~8)))
    val () = check "wide x0 without a root"
                   (null (solve (linear, one, mk (0.0, 1.0), 1e~8)))
    val () = check "narrow x0 with a root is kept"
                   (length (solve (linear, one, mk (5.0 - 1e~12, 5.0 + 1e~12), 1e~8)) = 1)
    val () =
      check "tol below the rounding width"
        (case solve (f, fp, mk (1.0, 2.0), 5e~14) of
             [r] => Interval.contains r (Math.sqrt 2.0) andalso Interval.width r < 1e~12
           | _ => false)
    val rs = solve (fn x => Interval.sub (Interval.sqr x) (sg 1.0), fp, mk (~2.0, 2.0), 1e~8)
    val () = check "derivative containing 0 keeps both roots"
                   (List.exists (fn r => Interval.contains r 1.0) rs andalso
                    List.exists (fn r => Interval.contains r ~1.0) rs)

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
