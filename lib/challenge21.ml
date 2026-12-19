open Base
open Util
open Mt19937

(*

Implement the MT19937 Mersenne Twister RNG

You can get the psuedocode for this from Wikipedia.

If you're writing in Python, Ruby, or (gah) PHP, your language is probably already giving you MT19937 as "rand()"; don't use rand(). Write the RNG yourself.

*)

(*

The coefficients for MT19937 are:

(w, n, m, r) = (32, 624, 397, 31)
a = 9908B0DF
(u, d) = (11, FFFFFFFF16)
(s, b) = (7, 9D2C568016)
(t, c) = (15, EFC6000016)
l = 18

*)

let run () =
  Stdio.printf
    "*** CHALLENGE 21: Implement the MT19937 Mersenne Twister RNG ***\n";
  assert (
    equal_list equal_int
      (initialize_state Int32.zero
      |> rand_sequence
      |> (fun s -> Sequence.take s 10)
      |> Sequence.to_list
      |> List.map ~f:int32_as_word_to_int)
      [
        2357136044;
        2546248239;
        3071714933;
        3626093760;
        2588848963;
        3684848379;
        2340255427;
        3638918503;
        1819583497;
        2678185683;
      ]);
  Stdio.printf "🎉 All assertions complete! 🎉\n"
