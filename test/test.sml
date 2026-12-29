(* test.sml — tests for sml-dice
   Reference vectors:
   - P(sum=2 | 2d6) = 1/36 (one way)
   - P(sum=7 | 2d6) = 6/36 (most likely)
   - P(sum=12 | 2d6) = 1/36
   - Total outcomes for 2d6 = 36
   - E[3d6] = 10.5 = 63/6 = 21/2
   - parse "3d6+2" round-trips
   - roll is deterministic given seed
*)
structure Tests =
struct
  open Harness

  fun runAll () =
    let
      val () = section "parse"
      val () = check "parse 2d6" (isSome (Dice.parse "2d6"))
      val () = check "parse 3d6+2" (isSome (Dice.parse "3d6+2"))
      val () = check "parse d6" (isSome (Dice.parse "d6"))
      val () = check "parse 1" (isSome (Dice.parse "1"))
      val () = check "parse empty = NONE" (not (isSome (Dice.parse "")))
      val () = check "parse garbage = NONE" (not (isSome (Dice.parse "xyz!")))

      val () = section "2d6 distribution"
      val d2d6 = Dice.distribution (valOf (Dice.parse "2d6"))
      val () = checkInt "36 total outcomes" (36,
        IntInf.toInt (List.foldl (fn ((_,c), acc) => acc + c) 0 d2d6))
      (* P(sum=2) = 1/36 *)
      val cnt2 = case List.find (fn (v,_) => v = 2) d2d6 of
                   SOME (_,c) => IntInf.toInt c | NONE => 0
      val () = checkInt "P(2)=1" (1, cnt2)
      (* P(sum=7) = 6/36 *)
      val cnt7 = case List.find (fn (v,_) => v = 7) d2d6 of
                   SOME (_,c) => IntInf.toInt c | NONE => 0
      val () = checkInt "P(7)=6" (6, cnt7)
      (* P(sum=12) = 1/36 *)
      val cnt12 = case List.find (fn (v,_) => v = 12) d2d6 of
                    SOME (_,c) => IntInf.toInt c | NONE => 0
      val () = checkInt "P(12)=1" (1, cnt12)

      val () = section "3d6 expected value"
      (* E[3d6] = 3 * 3.5 = 10.5 = 21/2 *)
      val (num, den) = Dice.expectedValue (valOf (Dice.parse "3d6"))
      (* Check: num * 2 = den * 21 *)
      val () = check "E[3d6]=21/2" (num * 2 = den * 21)

      val () = section "constant"
      val d5 = Dice.distribution (Dice.Const 5)
      val () = checkInt "Const 5: single outcome" (1, List.length d5)
      val () = check "Const 5: value=5,count=1" (d5 = [(5, 1)])

      val () = section "roll (seeded)"
      val st0 = Prng.SplitMix64.seed 0w42
      val (r1, st1) = Dice.roll (valOf (Dice.parse "2d6")) st0
      val (r2, _)   = Dice.roll (valOf (Dice.parse "2d6")) st0  (* same seed *)
      val () = check "roll is in [2,12]" (r1 >= 2 andalso r1 <= 12)
      val () = checkInt "roll same seed = same result" (r1, r2)
      val (r3, _) = Dice.roll (valOf (Dice.parse "2d6")) st1
      val () = check "roll different state differs or same (just no crash)" true

      val () = section "3d6+2 distribution"
      val d3d6p2 = Dice.distribution (valOf (Dice.parse "3d6+2"))
      (* E[3d6+2] = 12.5; range [5,20]; total 216 *)
      val total3 = IntInf.toInt (List.foldl (fn ((_,c), acc) => acc + c) 0 d3d6p2)
      val () = checkInt "total outcomes 3d6 = 216" (216, total3)
      val () = check "min value = 5" (case d3d6p2 of (v,_)::_ => v = 5 | _ => false)
      val (num2, den2) = Dice.expectedValue (valOf (Dice.parse "3d6+2"))
      val () = check "E[3d6+2]=25/2" (num2 * 2 = den2 * 25)

      val () = section "parse overflow (bounded, portable)"
      (* Out-of-range numbers must return the documented failure (NONE)
         and NEVER raise Overflow. On 32-bit MLton int, values > 2^31-1
         would raise via unchecked Int.fromString; on arbitrary-precision
         Poly/ML they would silently succeed. Both break the parser contract
         and cross-compiler determinism. Portable limit: 2147483647. *)
      (* isNone must be forced under the exception guard so a raise fails the
         check rather than escaping the whole suite. *)
      fun parsesToNone s = ((Dice.parse s) = NONE) handle _ => false
      val () = check "parse huge count '9999999999d6' = NONE (no raise)"
                 (parsesToNone "9999999999d6")
      val () = check "parse huge sides 'd9999999999' = NONE (no raise)"
                 (parsesToNone "d9999999999")
      (* Just over 2^31-1 = 2147483648 *)
      val () = check "parse '2147483648d6' just over 2^31 = NONE (no raise)"
                 (parsesToNone "2147483648d6")
      (* Boundary: exactly 2^31-1 = 2147483647 must still parse (in range) *)
      val () = check "parse '2147483647' at limit still parses"
                 (isSome (Dice.parse "2147483647"))
      (* Normal small case must remain unaffected *)
      val () = check "parse '3d6' still parses (normal case)"
                 (isSome (Dice.parse "3d6"))

      val () = section "large pools (counts past 2^31)"
      fun ev s = SOME (Dice.expectedValue (valOf (Dice.parse s))) handle _ => NONE
      val () = check "E[4d100] = 202" (ev "4d100" = SOME (202, 1))
      val () = check "E[12d6] = 42" (ev "12d6" = SOME (42, 1))
      val () = check "E[15d6] = 105/2" (ev "15d6" = SOME (105, 2))
      val () = check "E[1 - 12d6] = -41" (ev "1-12d6" = SOME (~41, 1))
      fun total s =
        List.foldl (fn ((_, c), acc) => acc + c) (0 : IntInf.int)
          (Dice.distributionExact (valOf (Dice.parse s)))
      val () = check "14d6 has 6^14 outcomes" (total "14d6" = 78364164096)
      val () = check "distributionExact agrees with distribution on 4d6kh3"
        (let val e = valOf (Dice.parse "4d6kh3")
         in Dice.distribution e = Dice.distributionExact e end)
      fun counts s =
        SOME (Dice.distribution (valOf (Dice.parse s))) handle Overflow => NONE
      fun count s v =
        case counts s of
          NONE => NONE
        | SOME d => Option.map #2 (List.find (fn (v', _) => v' = v) d)
      fun totalOf s =
        Option.map (List.foldl (fn ((_, c), acc) => acc + c) 0) (counts s)
      val () = check "distribution of 13d6 (last to fit 32 bits)"
        (totalOf "13d6" = SOME 13060694016)
      val () = check "distribution of 14d6 has 6^14 outcomes"
        (totalOf "14d6" = SOME 78364164096)
      val () = check "distribution of 6d100 has 100^6 outcomes"
        (totalOf "6d100" = SOME 1000000000000)
      val () = check "14d6: one way to roll 14, fourteen to roll 15"
        (count "14d6" 14 = SOME 1 andalso count "14d6" 15 = SOME 14)

      val () = section "zero dice and zero sides"
      val () = check "parse 2d0 = NONE" (parsesToNone "2d0")
      val () = check "parse d0 = NONE" (parsesToNone "d0")
      val () = check "parse 2d0kh1 = NONE" (parsesToNone "2d0kh1")
      val () = check "parse 2d6+1d0 = NONE" (parsesToNone "2d6+1d0")
      val () = check "parse 0d6 is no dice" (Dice.parse "0d6" = SOME (Dice.Roll (0, 6)))
      val () = check "0d6 is always 0" (Dice.distribution (Dice.Roll (0, 6)) = [(0, 1)])
      val () = check "0d6kh1 is always 0"
        (Dice.distribution (valOf (Dice.parse "0d6kh1")) = [(0, 1)])
      val () = checkInt "roll 0d6 = 0" (0, #1 (Dice.roll (Dice.Roll (0, 6)) st0))
      val () = check "2d1 still parses" (Dice.parse "2d1" = SOME (Dice.Roll (2, 1)))

      val () = section "malformed hand-built expressions raise Invalid"
      fun invalid name e =
        let
          fun raises f = (ignore (f ()); false) handle Dice.Invalid _ => true | _ => false
        in
          check (name ^ ": distribution") (raises (fn () => Dice.distribution e));
          check (name ^ ": expectedValue") (raises (fn () => Dice.expectedValue e));
          check (name ^ ": roll") (raises (fn () => Dice.roll e st0))
        end
      val d6 = Dice.Roll (1, 6)
      val () = invalid "no sides" (Dice.Roll (2, 0))
      val () = invalid "no sides, no dice" (Dice.Roll (0, 0))
      val () = invalid "negative sides" (Dice.Roll (1, ~6))
      val () = invalid "keep high over a sum" (Dice.KeepHigh (Dice.Add (d6, d6), 1))
      val () = invalid "keep low over a constant" (Dice.KeepLow (Dice.Const 3, 1))
      val () = invalid "negative keep high" (Dice.KeepHigh (Dice.Roll (2, 6), ~1))
      val () = invalid "negative keep low" (Dice.KeepLow (Dice.Roll (2, 6), ~1))
      val () = invalid "nested in a sum" (Dice.Sub (d6, Dice.Roll (1, 0)))
      val () = check "keeping more dice than rolled is fine"
        (Dice.distribution (Dice.KeepHigh (d6, 5)) = Dice.distribution d6)
      (* last: without the check this one never comes back on Poly/ML *)
      val () = invalid "negative count" (Dice.Roll (~1, 6))
    in
      Harness.run ()
    end

  val run = runAll
end
