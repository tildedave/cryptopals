open Base
open Util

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
let w, n, m, r = (32, 624, 397, 31)
let a = 0x9908B0DFl
let u, d = (11, 0xFFFFFFFFl)
let s, b = (7, 0x9D2C5680l)
let t, c = (15, 0xEFC60000l)
let f = 1812433253l
let l = 18

type mt_state = { state_array : int32 array; mutable state_index : int }

let initialize_state seed =
  let open Int32.O in
  Sequence.unfold ~init:(Int32.zero, seed) ~f:(fun (i, seed) ->
      let next_seed = (f * (seed lxor (seed lsr Int.(w - 2)))) + i in
      Some (next_seed, (i + Int32.one, next_seed)))
  |> (fun s -> Sequence.take s n)
  |> Sequence.to_array
  |> fun s -> { state_array = s; state_index = 0 }

let umask =
  let open Int32.O in
  0xffffffffl lsl r

let lmask =
  let open Int32.O in
  0xffffffffl lsr Int.(w - r)

let random_int32 state =
  let k = state.state_index in
  let j = imod (k - (n - 1)) n in
  let x, xA =
    let open Int32.O in
    let x =
      state.state_array.(k) land umask lor (state.state_array.(j) land lmask)
    in
    let xA = x lsr 1 in
    (x, if equal_int32 zero (x land Int32.one) then xA else xA lxor a)
  in
  let j = imod (k - (n - m)) n in
  let x =
    let open Int32.O in
    state.state_array.(j) lxor xA
  in
  state.state_array.(k) <- x;
  state.state_index <- imod (k + 1) n;
  let open Int32.O in
  let y = x lxor (x lsr u) in
  let y = y lxor ((y lsl s) land b) in
  let y = y lxor ((y lsl t) land c) in
  y lxor (y lsr l)

let%test_unit "initial state" =
  [%test_result: int list]
    ~expect:
      [
        0;
        1;
        1812433255;
        1900727105;
        1208447044;
        2481403966;
        4042607538;
        337614300;
        3232553940;
        1018809052;
        3202401494;
        1775180719;
        3192392114;
        594215549;
        184016991;
        829906058;
        610491522;
        3879932251;
        3139825610;
        297902587;
      ]
    (List.take
       (Array.to_list
          (Array.map ~f:int32_as_word_to_int
             (initialize_state Int32.zero).state_array))
       20)

let rand_sequence state =
  Sequence.unfold ~init:state ~f:(fun state -> Some (random_int32 state, state))

let%test_unit "mersenne twister initial values" =
  [%test_result: int list]
    (initialize_state Int32.zero
    |> rand_sequence
    |> (fun s -> Sequence.take s 10)
    |> Sequence.to_list
    |> List.map ~f:int32_as_word_to_int)
    ~expect:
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
      ]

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
