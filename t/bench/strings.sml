(* String library: concat, substring, fields, translate. *)
fun reps 0 _ acc = acc | reps n x acc = reps (n - 1) x (x :: acc);
fun benchmark () =
  let val big = String.concat (reps 4000 "abc,de f" [])
      fun go 0 a = a
        | go n a =
            let val fs = String.fields (fn c => c = #",") big
                val up = String.translate (fn c => str (Char.toUpper c)) big
                val s = String.substring (big, 5, 20000)
                val m = String.map Char.toUpper s
                val j = String.concatWith ";" fs
            in go (n - 1) (a + length fs + size up + size s + size m + size j) end
  in go 5 0 end;
