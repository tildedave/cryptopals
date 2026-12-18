open Mersenne

(*

Implement the MT19937 Mersenne Twister RNG

You can get the psuedocode for this from Wikipedia.

If you're writing in Python, Ruby, or (gah) PHP, your language is probably already giving you MT19937 as "rand()"; don't use rand(). Write the RNG yourself.

*)

(*

The coefficients for MT19937 are:

(w, n, m, r) = (32, 624, 397, 31)
a = 9908B0DF16
(u, d) = (11, FFFFFFFF16)
(s, b) = (7, 9D2C568016)
(t, c) = (15, EFC6000016)
l = 18

*)

(* let run () =
    Printf.printf "*** CHALLENGE 21: Implement the MT19937 Mersenne Twister RNG ***\n";
    let a = new mersenne_state 1 in
    1
    Blaaaaah *)
