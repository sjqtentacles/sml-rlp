(* test.sml — RLP test vectors from Ethereum EIP tests *)

structure Tests =
struct

  open Rlp

  (* Helper: convert a string to a hex dump for readable error messages *)
  fun hexOf (s : string) : string =
    let
      fun byteHex c =
        let
          val n  = Char.ord c
          val hi = n div 16
          val lo = n mod 16
          fun hex d = if d < 10 then Char.chr (d + 48) else Char.chr (d + 87)
        in
          String.implode [hex hi, hex lo]
        end
    in
      String.concat (List.map byteHex (String.explode s))
    end

  (* ------------------------------------------------------------------ *)
  (* Byte string helpers using Char.chr (no \x escapes)                  *)
  (* ------------------------------------------------------------------ *)

  (* 0x80 = 128 *)
  val byte80 = String.str (Char.chr 128)
  (* 0x81 = 129 *)
  val byte81 = String.str (Char.chr 129)
  (* 0x83 = 131 *)
  val byte83 = String.str (Char.chr 131)
  (* 0xb8 = 184 *)
  val byteB8 = String.str (Char.chr 184)
  (* 0xc0 = 192 *)
  val byteC0 = String.str (Char.chr 192)
  (* 0xc8 = 200 *)
  val byteC8 = String.str (Char.chr 200)
  (* 0xc6 = 198 *)
  val byteC6 = String.str (Char.chr 198)
  (* 0xc7 = 199 *)
  val byteC7 = String.str (Char.chr 199)

  (* 56 characters — triggers the long-string path (56+ bytes) *)
  val loremIpsum =
    "Lorem ipsum dolor sit amet, consectetur adipiscing elit!"

  fun run () =
    let
      val _ = Harness.reset ()
    in

      (* ---- Section 1: Bytes encoding ---- *)
      Harness.section "Bytes encoding";

      (* 1. Empty string -> 0x80 *)
      Harness.checkString "empty string encodes to 0x80"
        (byte80, encode (Bytes ""));

      (* 2. Single byte 0x00 -> 0x00 *)
      Harness.checkString "single byte 0x00"
        (String.str (Char.chr 0), encode (Bytes (String.str (Char.chr 0))));

      (* 3. Single byte 0x01 -> 0x01 *)
      Harness.checkString "single byte 0x01"
        (String.str (Char.chr 1), encode (Bytes (String.str (Char.chr 1))));

      (* 4. Single byte 0x7f -> 0x7f *)
      Harness.checkString "single byte 0x7f"
        (String.str (Char.chr 127), encode (Bytes (String.str (Char.chr 127))));

      (* 5. Single byte 0x80 -> 0x81 0x80 (two bytes) *)
      Harness.checkString "single byte 0x80 encodes with length prefix"
        (byte81 ^ String.str (Char.chr 128),
         encode (Bytes (String.str (Char.chr 128))));

      (* 6. Short string "dog" -> 0x83 "dog" *)
      Harness.checkString "short string dog"
        (byte83 ^ "dog", encode (Bytes "dog"));

      (* 7. Long string (56 chars) -> 0xb8 0x38 <string> *)
      (* 0x38 = 56 decimal *)
      Harness.checkString "long string 56 chars"
        (byteB8 ^ String.str (Char.chr 56) ^ loremIpsum,
         encode (Bytes loremIpsum));

      (* 8. String "cat" *)
      Harness.checkString "short string cat"
        (String.str (Char.chr 131) ^ "cat", encode (Bytes "cat"));

      (* ---- Section 2: List encoding ---- *)
      Harness.section "List encoding";

      (* 9. Empty list -> 0xc0 *)
      Harness.checkString "empty list encodes to 0xc0"
        (byteC0, encode (List []));

      (* 10. List ["cat","dog"] -> 0xc8 0x83 "cat" 0x83 "dog" *)
      Harness.checkString "list [cat, dog]"
        (byteC8 ^ String.str (Char.chr 131) ^ "cat" ^
                  String.str (Char.chr 131) ^ "dog",
         encode (List [Bytes "cat", Bytes "dog"]));

      (* 11. Nested list [ [], [[]], [[], [[]]] ]
            [ ]           -> c0
            [ [] ]        -> c1 c0
            [ [], [[]] ]  -> c3 c0 c1 c0
            outer: c0 + c1 c0 + c3 c0 c1 c0
                 = 1 + 2 + 4 = 7 bytes payload -> c7 ... *)
      Harness.checkString "nested list [[], [[]], [[], [[]]]]"
        (String.str (Char.chr 199) ^
         String.str (Char.chr 192) ^
         String.str (Char.chr 193) ^ String.str (Char.chr 192) ^
         String.str (Char.chr 195) ^ String.str (Char.chr 192) ^
           String.str (Char.chr 193) ^ String.str (Char.chr 192),
         encode (List [ List []
                      , List [List []]
                      , List [List [], List [List []]]
                      ]));

      (* ---- Section 3: BigInt encoding ---- *)
      Harness.section "BigInt encoding";

      (* 12. Integer 0 -> 0x80 (empty bytes) *)
      Harness.checkString "encodeBigInt 0"
        (byte80, encodeBigInt (IntInf.fromInt 0));

      (* 13. Integer 1 -> 0x01 *)
      Harness.checkString "encodeBigInt 1"
        (String.str (Char.chr 1), encodeBigInt (IntInf.fromInt 1));

      (* 14. Integer 127 -> 0x7f *)
      Harness.checkString "encodeBigInt 127"
        (String.str (Char.chr 127), encodeBigInt (IntInf.fromInt 127));

      (* 15. Integer 128 -> 0x81 0x80 *)
      Harness.checkString "encodeBigInt 128"
        (byte81 ^ String.str (Char.chr 128),
         encodeBigInt (IntInf.fromInt 128));

      (* 16. Integer 1024 = 0x0400 -> 0x82 0x04 0x00 *)
      Harness.checkString "encodeBigInt 1024"
        (String.str (Char.chr 130) ^ String.str (Char.chr 4) ^ String.str (Char.chr 0),
         encodeBigInt (IntInf.fromInt 1024));

      (* ---- Section 4: Decode ---- *)
      Harness.section "Decode";

      (* 17. Decode empty string encoding *)
      Harness.check "decode empty bytes"
        (decode byte80 = Bytes "");

      (* 18. Decode "dog" encoding *)
      Harness.check "decode dog"
        (decode (byte83 ^ "dog") = Bytes "dog");

      (* 19. Decode empty list *)
      Harness.check "decode empty list"
        (decode byteC0 = List []);

      (* 20. Decode [cat, dog] *)
      Harness.check "decode [cat, dog]"
        (decode (byteC8 ^ String.str (Char.chr 131) ^ "cat" ^
                           String.str (Char.chr 131) ^ "dog")
         = List [Bytes "cat", Bytes "dog"]);

      (* ---- Section 5: Roundtrip ---- *)
      Harness.section "Roundtrip encode/decode";

      (* 21. Roundtrip empty bytes *)
      Harness.check "roundtrip Bytes empty"
        (decode (encode (Bytes "")) = Bytes "");

      (* 22. Roundtrip dog *)
      Harness.check "roundtrip Bytes dog"
        (decode (encode (Bytes "dog")) = Bytes "dog");

      (* 23. Roundtrip long string *)
      Harness.check "roundtrip Bytes loremIpsum"
        (decode (encode (Bytes loremIpsum)) = Bytes loremIpsum);

      (* 24. Roundtrip nested list *)
      let
        val nested = List [ List []
                          , List [List []]
                          , List [List [], List [List []]]
                          ]
      in
        Harness.check "roundtrip nested list"
          (decode (encode nested) = nested)
      end;

      (* 25. BigInt roundtrip 0 *)
      Harness.check "decodeBigInt (encodeBigInt 0) = 0"
        (decodeBigInt (encodeBigInt (IntInf.fromInt 0)) = IntInf.fromInt 0);

      (* 26. BigInt roundtrip 1024 *)
      Harness.check "decodeBigInt (encodeBigInt 1024) = 1024"
        (decodeBigInt (encodeBigInt (IntInf.fromInt 1024)) = IntInf.fromInt 1024);

      (* 27. BigInt roundtrip large number *)
      let
        val big = IntInf.fromInt 1000000000
      in
        Harness.check "decodeBigInt roundtrip 1000000000"
          (decodeBigInt (encodeBigInt big) = big)
      end;

      (* ---- Section 6: Error handling ---- *)
      Harness.section "Error handling";

      (* 28. Empty input raises *)
      Harness.checkRaises "decode empty string raises"
        (fn () => decode "");

      (* 29. Truncated input raises *)
      Harness.checkRaises "decode truncated bytes raises"
        (fn () => decode (byte83 ^ "do"));

      (* 30. Trailing bytes raises *)
      Harness.checkRaises "decode with trailing byte raises"
        (fn () => decode (byte80 ^ String.str (Char.chr 0)));

      (* 31. encodeBigInt negative raises *)
      Harness.checkRaises "encodeBigInt negative raises"
        (fn () => encodeBigInt (IntInf.fromInt ~1));

      (* ---- Section 7: decodeOpt (total decode) ---- *)
      Harness.section "decodeOpt";

      (* 32. decodeOpt of valid input = SOME (same as decode) *)
      Harness.check "decodeOpt valid bytes = SOME (decode ...)"
        (decodeOpt (byte83 ^ "dog") = SOME (decode (byte83 ^ "dog")));
      Harness.check "decodeOpt empty bytes = SOME (Bytes \"\")"
        (decodeOpt byte80 = SOME (Bytes ""));
      Harness.check "decodeOpt [cat, dog] = SOME list"
        (decodeOpt (byteC8 ^ String.str (Char.chr 131) ^ "cat" ^
                              String.str (Char.chr 131) ^ "dog")
         = SOME (List [Bytes "cat", Bytes "dog"]));

      (* 33. decodeOpt of malformed input = NONE (instead of raising) *)
      Harness.check "decodeOpt empty string = NONE"
        (decodeOpt "" = NONE);
      Harness.check "decodeOpt truncated = NONE"
        (decodeOpt (byte83 ^ "do") = NONE);
      Harness.check "decodeOpt trailing bytes = NONE"
        (decodeOpt (byte80 ^ String.str (Char.chr 0)) = NONE);
      (* a long-string header claiming more bytes than present *)
      Harness.check "decodeOpt bad length prefix = NONE"
        (decodeOpt (byteB8 ^ String.str (Char.chr 56) ^ "short") = NONE);

      (* 34. round-trip: decodeOpt (encode v) = SOME v *)
      Harness.check "decodeOpt (encode loremIpsum) = SOME (Bytes loremIpsum)"
        (decodeOpt (encode (Bytes loremIpsum)) = SOME (Bytes loremIpsum));
      let
        val nested = List [ List []
                          , List [List []]
                          , List [List [], List [List []]]
                          ]
      in
        Harness.check "decodeOpt (encode nested) = SOME nested"
          (decodeOpt (encode nested) = SOME nested)
      end;

      (* ---- Bounds, canonical form, huge lengths ---- *)
      Harness.section "Malformed and non-canonical input";

      let
        fun bytes ns = String.implode (List.map Char.chr ns)
        (* Rejection must be the documented Fail, not Overflow or Subscript. *)
        fun rejects name ns =
          Harness.check name
            ((ignore (decode (bytes ns)); false)
             handle Fail _ => true | _ => false)
        fun accepts name (ns, v) =
          Harness.check name
            ((decode (bytes ns) = v andalso encode v = bytes ns)
             handle _ => false)
        fun rejectsInt name ns =
          Harness.check name
            ((ignore (decodeBigInt (bytes ns)); false)
             handle Fail _ => true | _ => false)
        fun fill n = List.tabulate (n, fn _ => 97)
        fun str n = String.implode (List.tabulate (n, fn _ => #"a"))
      in
        (* An item may not run past the end of the list that holds it. *)
        rejects "item overruns nested list" [0xc4, 0xc1, 0x82, 0x61, 0x62];
        rejects "nested list overruns outer list" [0xc1, 0xc1, 0x61];
        rejects "item overruns outer list, bytes present" [0xc1, 0x82, 0x61, 0x62];
        accepts "item ends exactly at list end"
          ([0xc4, 0xc3, 0x82, 0x61, 0x62], List [List [Bytes "ab"]]);
        rejects "list payload longer than the input" [0xc2, 0x61];

        (* Each value has exactly one encoding. *)
        rejects "0x81 prefix on a byte below 0x80" [0x81, 0x05];
        rejects "0x81 prefix on 0x7f" [0x81, 0x7f];
        accepts "0x81 prefix on 0x80" ([0x81, 0x80], Bytes byte80);
        rejects "long string form, 1 byte" [0xb8, 0x01, 0x61];
        rejects "long string form, 55 bytes" ([0xb8, 55] @ fill 55);
        accepts "long string form, 56 bytes" ([0xb8, 56] @ fill 56, Bytes (str 56));
        rejects "long list form, empty" [0xf8, 0x00];
        rejects "long list form, 55 bytes" ([0xf8, 55] @ fill 55);
        accepts "long list form, 56 bytes"
          ([0xf8, 56] @ fill 56, List (List.tabulate (56, fn _ => Bytes "a")));
        rejects "list length is a zero in two bytes" [0xf9, 0x00, 0x00];
        rejects "string length with a leading zero" ([0xb9, 0x00, 56] @ fill 56);
        rejects "list length with a leading zero" ([0xf9, 0x00, 56] @ fill 56);
        accepts "two-byte string length" ([0xb9, 0x01, 0x00] @ fill 256, Bytes (str 256));

        (* Lengths at and beyond the range of a 32-bit int. *)
        rejects "string length 2^31-1" [0xbb, 0x7f, 0xff, 0xff, 0xff];
        rejects "string length 2^32-1" [0xbb, 0xff, 0xff, 0xff, 0xff];
        rejects "list length 2^31-1" [0xfb, 0x7f, 0xff, 0xff, 0xff];
        rejects "string length 2^64-1" (0xbf :: List.tabulate (8, fn _ => 0xff));
        rejects "list length 2^64-1" (0xff :: List.tabulate (8, fn _ => 0xff));

        (* Integers have no leading zero bytes; zero is the empty string. *)
        rejectsInt "decodeBigInt leading zero" [0x82, 0x00, 0x01];
        rejectsInt "decodeBigInt single zero byte" [0x00];
        Harness.check "decodeBigInt inner zero byte is fine"
          (decodeBigInt (bytes [0x82, 0x01, 0x00]) = IntInf.fromInt 256);

        (* Exponential time (it would never finish) if bytes past the end of a
           nested list were read again by the enclosing one. *)
        rejects "chain of 150 overrunning lists"
          (List.concat (List.tabulate (75, fn _ => [0xc3, 0xc1])) @ [0,0,0,0,0,0])
      end;

      (* ---- Section 8: sml-check properties ---- *)
      Harness.section "sml-check properties";

      (* An arbitrary-byte string generator: RLP `Bytes` carry raw bytes, not
         text, so we exercise the full 0..255 range rather than printable
         ASCII only. *)
      let
        val genByte = Check.charRange (Char.chr 0, Char.chr 255)
        val genBytesStr = Check.stringOf genByte

        (* A recursive `value` generator over Bytes/List, depth-capped via
           Check.sized so encode/decode nesting stays small and fast. *)
        fun genValueAt 0 = Check.map Bytes genBytesStr
          | genValueAt d =
              Check.oneof
                [ Check.map Bytes genBytesStr
                , Check.map List (Check.listOf (genValueAt (d - 1)))
                ]
        val genValue = Check.sized (fn n => genValueAt (Int.min (n, 3)))

        fun showValue (Bytes s) = "Bytes(" ^ hexOf s ^ ")"
          | showValue (List vs) = "[" ^ String.concatWith "," (List.map showValue vs) ^ "]"

        (* 35. decode (encode v) = v for a recursive Bytes/List value. *)
        val () =
          Harness.check "prop: decode (encode v) = v"
            (case Check.quickCheck
                    (Check.forAll genValue showValue
                       (fn v => decode (encode v) = v)) of
                 Check.Passed _ => true
               | Check.Failed _ => false)

        (* 36. decodeOpt (encode v) = SOME v for a recursive Bytes/List value. *)
        val () =
          Harness.check "prop: decodeOpt (encode v) = SOME v"
            (case Check.quickCheck
                    (Check.forAll genValue showValue
                       (fn v => decodeOpt (encode v) = SOME v)) of
                 Check.Passed _ => true
               | Check.Failed _ => false)

        (* 37. decodeOpt is total: it never raises, even on arbitrary
           (almost certainly malformed) byte strings. *)
        val () =
          Harness.check "prop: decodeOpt never raises on arbitrary input"
            (case Check.quickCheck
                    (Check.forAll genBytesStr (fn s => hexOf s)
                       (fn s => (ignore (decodeOpt s); true) handle _ => false)) of
                 Check.Passed _ => true
               | Check.Failed _ => false)

        (* 38. decodeBigInt (encodeBigInt n) = n for non-negative n (kept
           within MLton's 31-bit default `int` bound before lifting to
           IntInf, since Check.choose itself operates on native `int`). *)
        val genNonNegBigInt =
          Check.map IntInf.fromInt (Check.choose (0, 1000000000))
        val () =
          Harness.check "prop: decodeBigInt (encodeBigInt n) = n"
            (case Check.quickCheck
                    (Check.forAll genNonNegBigInt IntInf.toString
                       (fn n => decodeBigInt (encodeBigInt n) = n)) of
                 Check.Passed _ => true
               | Check.Failed _ => false)
      in
        ()
      end;

      Harness.run ()
    end

end
