structure Interval :> INTERVAL =
struct
  type ivl = { lo : real, hi : real }

  exception Divide

  fun nudge (x : real) : real = Real.abs x * 1e~14 + 1e~300

  fun make (lo : real, hi : real) : ivl =
    if Real.isNan lo orelse Real.isNan hi
    then raise Fail "Interval.make: NaN endpoint"
    else if lo > hi then raise Fail "Interval.make: lo > hi"
    else {lo=lo, hi=hi}

  fun singleton (x : real) : ivl = {lo=x, hi=x}

  fun width ({lo, hi} : ivl) : real = hi - lo
  (* the sum of two finite endpoints can overflow; their halves cannot *)
  fun mid   ({lo, hi} : ivl) : real =
    let val s = lo + hi
    in if Real.isFinite s then s / 2.0 else lo / 2.0 + hi / 2.0 end

  fun contains ({lo, hi} : ivl) (x : real) : bool = lo <= x andalso x <= hi

  fun hull (a : ivl) (b : ivl) : ivl =
    {lo = Real.min (#lo a, #lo b), hi = Real.max (#hi a, #hi b)}

  fun intersect (a : ivl) (b : ivl) : ivl option =
    let val lo = Real.max (#lo a, #lo b)
        val hi = Real.min (#hi a, #hi b)
    in if lo <= hi then SOME {lo=lo, hi=hi} else NONE end

  fun add ({lo=a, hi=b} : ivl) ({lo=c, hi=d} : ivl) : ivl =
    let val lo = a + c
        val hi = b + d
        val n  = nudge (Real.abs lo + Real.abs hi)
    in {lo = lo - n, hi = hi + n} end

  fun neg ({lo, hi} : ivl) : ivl = {lo = ~hi, hi = ~lo}

  fun sub (a : ivl) (b : ivl) : ivl = add a (neg b)

  fun mul ({lo=a, hi=b} : ivl) ({lo=c, hi=d} : ivl) : ivl =
    let val p0 = a*c
        val p1 = a*d
        val p2 = b*c
        val p3 = b*d
        val lo = Real.min (Real.min (p0, p1), Real.min (p2, p3))
        val hi = Real.max (Real.max (p0, p1), Real.max (p2, p3))
        val n  = nudge (Real.abs lo + Real.abs hi)
    in {lo = lo - n, hi = hi + n} end

  fun divide (a : ivl) ({lo=c, hi=d} : ivl) : ivl =
    if c <= 0.0 andalso d >= 0.0 then raise Divide
    else mul a {lo = 1.0/d, hi = 1.0/c}

  fun abs_ ({lo, hi} : ivl) : ivl =
    if lo >= 0.0 then {lo=lo, hi=hi}
    else if hi <= 0.0 then {lo = ~hi, hi = ~lo}
    else {lo=0.0, hi=Real.max (~lo, hi)}

  (* lower bound for a quantity known to be >= 0 *)
  fun below (x : real) : real = Real.max (0.0, x - nudge x)

  fun sqr ({lo, hi} : ivl) : ivl =
    if lo >= 0.0 then
      let val n = nudge (hi*hi)
      in {lo = below (lo*lo), hi = hi*hi + n} end
    else if hi <= 0.0 then
      let val n = nudge (lo*lo)
      in {lo = below (hi*hi), hi = lo*lo + n} end
    else
      let val m = Real.max (~lo, hi)
          val n = nudge (m*m)
      in {lo = 0.0, hi = m*m + n} end

  fun sqrt_ ({lo, hi} : ivl) : ivl =
    if lo < 0.0 then raise Fail "Interval.sqrt_: lo < 0"
    else
      let val slo = Math.sqrt lo
          val shi = Math.sqrt hi
      in {lo = below slo, hi = shi + nudge shi} end

  fun exp_ ({lo, hi} : ivl) : ivl =
    let val elo = Math.exp lo
        val ehi = Math.exp hi
        (* exp is positive: widen by a relative amount and one subnormal step,
           so that tiny values keep a positive lower bound *)
        val lo' = Real.max (0.0, elo - (elo * 1e~14 + Real.minPos))
    in {lo = lo', hi = ehi + nudge ehi} end

  fun ln_ ({lo, hi} : ivl) : ivl =
    if lo <= 0.0 then raise Fail "Interval.ln_: lo <= 0"
    else
      let val llo = Math.ln lo
          val lhi = Math.ln hi
      in {lo = llo - nudge (Real.abs llo), hi = lhi + nudge (Real.abs lhi)} end

  (* Enclosure of a 2*pi-periodic wave g with maxima 1 at peak + 2k*pi and
     minima -1 at trough + 2k*pi. *)
  fun wave (g : real -> real, peak, trough) ({lo, hi} : ivl) : ivl =
    let
      val pi2 = 2.0 * Math.pi
      val w   = hi - lo
      (* Is some c + 2k*pi in [lo, hi]? The slack covers the rounding of the
         quotients, so for huge arguments the answer errs towards yes. Whole
         numbers are kept as reals: they may not fit an int. *)
      fun hits c =
        let
          val a = (lo - c) / pi2
          val b = (hi - c) / pi2
          fun slack q = 1e~15 * Real.abs q
        in Real.realCeil (a - slack a) <= Real.realFloor (b + slack b) end
    in
      (* also taken when w is infinite or NaN *)
      if not (w < pi2) then {lo = ~1.0, hi = 1.0}
      else
        let
          val slo = g lo
          val shi = g hi
          val mn  = ref (Real.min (slo, shi))
          val mx  = ref (Real.max (slo, shi))
          val ()   = if hits peak then mx := 1.0 else ()
          val ()   = if hits trough then mn := ~1.0 else ()
          val n    = nudge 1.0
        in {lo = !mn - n, hi = !mx + n} end
    end

  val sin_ = wave (Math.sin, Math.pi / 2.0, ~(Math.pi / 2.0))
  val cos_ = wave (Math.cos, 0.0, Math.pi)

  fun intervalNewton {f, fPrime, x0, tol} =
    let
      fun narrow (x : ivl) : ivl list =
        let
          val m    = mid x
          val fm   = f (singleton m)
          val fp   = fPrime x
          val step = divide fm fp
          val nx   = sub (singleton m) step
        in
          case intersect x nx of
            NONE    => []
          | SOME x' => [x']
        end handle Divide => [x]

      fun go (x : ivl) iter : ivl list =
        if iter > 100 then [x]
        else if width x < tol then [x]
        else
          let val narrowed = narrow x
          in case narrowed of
               []    => []
             | [x'] =>
                 if width x' < tol then [x']
                 else if width x' >= width x * 0.9 then [x']
                 else go x' (iter+1)
             | xs => List.concat (List.map (fn xi => go xi (iter+1)) xs)
          end

      val raw = go x0 0

      (* Narrow further while that still shrinks the interval: a derivative
         containing 0, or a tol below the rounding width, never gets there. *)
      fun refine (x, iter) : ivl list =
        if width x < tol orelse iter > 1000 then [x]
        else
          case narrow x of
            []   => []
          | [x'] => if width x' < width x then refine (x', iter + 1) else [x']
          | xs   => List.concat (List.map (fn xi => refine (xi, iter + 1)) xs)

      (* f x excluding 0 proves there is no root in x; if f is not defined on
         all of x, nothing is proved. *)
      fun mayHaveRoot x =
        let val {lo, hi} : ivl = f x
        in not (lo > 0.0 orelse hi < 0.0) end
        handle Divide => true | Fail _ => true
    in
      List.filter mayHaveRoot
        (List.concat (List.map (fn x => refine (x, 0)) raw))
    end
end
