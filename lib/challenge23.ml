open Base
open Mt19937

let is_bit_set (x : int32) l =
  let mask = Int32.( lsl ) Int32.one l in
  let open Int32.O in
  not (equal_int32 Int32.zero (x land mask))

let%test_unit "is_bit_set" =
  [%test_result: bool] (is_bit_set 0xFFFFFFFEl 0) ~expect:false

let%test_unit "is_bit_set (2)" =
  [%test_result: bool] (is_bit_set 0xFFFFFFFEl 1) ~expect:true

let%test_unit "is_bit_set (3)" =
  [%test_result: bool] (is_bit_set 0x0423FFEFl 31) ~expect:false

let unlsr y ~l =
  (* l = 0 -> y = 0, can't recover x *)
  let result = ref Int32.zero in
  for i = 31 downto 0 do
    let is_set =
      if i > 31 - l then is_bit_set y i
      else Stdlib.Bool.logxor (is_bit_set y i) (is_bit_set !result (i + l))
    in
    if is_set then
      let open Int32.O in
      result := !result lor (Int32.one lsl i)
  done;
  !result

let%test_unit "unlsl" =
  [%test_result: int32]
    (let open Int32.O in
     unlsr (0x0423FFEFl lxor (0x0423FFEFl lsr 16)) ~l:16)
    ~expect:0x0423FFEFl

let unlsl_magic y ~l ~m =
  let result = ref Int32.zero in
  for i = 0 to 31 do
    let is_set =
      if i < l then is_bit_set y i
      else
        Stdlib.Bool.logxor (is_bit_set y i)
          (Stdlib.Bool.logand (is_bit_set !result (i - l)) (is_bit_set m i))
    in
    if is_set then
      let open Int32.O in
      result := !result lor (Int32.one lsl i)
  done;
  !result

let%test_unit "unlsl_magic" =
  [%test_result: int32]
    (let open Int32.O in
     unlsl_magic
       (0x0423FFEFl lxor ((0x0423FFEFl lsl 16) land 0x9d2c5680l))
       ~l:16 ~m:0x9d2c5680l)
    ~expect:0x0423FFEFl

let%test_unit "unlsl_magic (2)" =
  [%test_result: int32]
    (let open Int32.O in
     unlsl_magic
       (0x0423FFEFl lxor ((0x0423FFEFl lsl 7) land 0x9d2c5680l))
       ~l:7 ~m:0x9d2c5680l)
    ~expect:0x0423FFEFl

let%test_unit "unlsl_magic (3)" =
  [%test_result: int32]
    (let open Int32.O in
     unlsl_magic
       (-1850525389l lxor ((-1850525389l lsl 7) land 0x9d2c5680l))
       ~l:7 ~m:0x9d2c5680l)
    ~expect:(-1850525389l)

let%test_unit "unlsl_magic (4)" =
  [%test_result: int32]
    (let open Int32.O in
     unlsl_magic
       (-1850525389l lxor ((-1850525389l lsl 16) land 0x9d2c5680l))
       ~l:16 ~m:0x9d2c5680l)
    ~expect:(-1850525389l)

let untemper z =
  z |> unlsr ~l:Mt19937.l
  |> unlsl_magic ~l:Mt19937.t ~m:Mt19937.c
  |> unlsl_magic ~l:Mt19937.s ~m:Mt19937.b
  |> unlsr ~l:Mt19937.u

let%test_unit "untemper" =
  [%test_result: int32]
    (untemper (Mt19937.temper (-1851716334l)))
    ~expect:(-1851716334l)

let run () =
  Stdio.printf "*** CHALLENGE 23: Clone an MT19937 RNG from its output ***\n";
  let state = Mt19937.initialize_state (Random.int32 Int32.max_value) in
  let randoms = Sequence.take (rand_sequence state) 624 in
  let dupe_state : mt_state =
    {
      state_array = Array.map ~f:untemper @@ Sequence.to_array randoms;
      state_index = 0;
    }
  in
  let rest_numbers =
    Sequence.zip (rand_sequence state) (rand_sequence dupe_state)
  in
  assert (
    Sequence.for_all
      ~f:(fun (x, y) -> equal_int32 x y)
      (Sequence.take rest_numbers 10));
  Stdio.printf "duped random number state: %s\n"
  @@ Sexp.to_string
       ([%sexp_of: (int32 * int32) list]
          (Sequence.to_list (Sequence.take rest_numbers 5)));
  Stdio.printf "🎉 All assertions complete! 🎉\n"

(* tempering: *)
(* undoing a lsr is:
      z = y ^ (y >> l) --> (32 - l) top bits of z are the top bits of y
 *)
(* let y = x lxor (x lsr u) in
   let y = y lxor ((y lsl s) land b) in
   let y = y lxor ((y lsl t) land c) in
   y lxor (y lsr l) *)
