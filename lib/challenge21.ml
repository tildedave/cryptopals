open Base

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

(* MT19937 coefficients *)
let (w, n, m, r) = (32, 624, 397, 31)
let a = 0x9908B0DF
let (u, d) = (11, 0xFFFFFFFF)
let (s, b) = (7, 0x9D2C5680)
let (t, c) = (15, 0xEFC60000)
let f = Int32.of_int_exn 1812433253
let l = 18

let initialize_state seed =
    let open Int32.O in
    Sequence.unfold ~init:(Int32.zero, seed) ~f:(fun (i, seed) ->
        let next_seed = (f * (seed lxor (seed lsr Int.(w - 2)))) + i in
        Some (next_seed, (i + Int32.one, next_seed)))
    |> (fun s -> Sequence.take s n)
    |> Sequence.to_array

(* let run () =
    Printf.printf "*** CHALLENGE 21: Implement the MT19937 Mersenne Twister RNG ***\n";
    let a = new mersenne_state 1 in
    1
    Blaaaaah *)
