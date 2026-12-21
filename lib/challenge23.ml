open Base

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

let unlsr y (l : int) =
  let open Int32.O in
  y lxor (y lsr l)

let%test_unit "unlsl" =
  [%test_result: int32]
    (let open Int32.O in
     unlsr (0x0423FFEFl lxor (0x0423FFEFl lsr 16)) 16)
    ~expect:0x0423FFEFl

let unlsl_magic y (l : int) m =
  let open Int32.O in
  y lxor ((y lsl l) land m)

let%test_unit "unlsl_magic" =
  [%test_result: int32]
    (let open Int32.O in
     unlsl_magic
       (0x0423FFEFl lxor ((0x0423FFEFl lsl 16) land 0x9d2c5680l))
       16 0x9d2c5680l)
    ~expect:0x0423FFEFl

let run () =
  Stdio.printf "*** CHALLENGE 23: Clone an MT19937 RNG from its output ***\n"
(* tempering: *)
(* undoing a lsr is:
      z = y ^ (y >> l) --> (32 - l) top bits of z are the top bits of y
 *)
(* let y = x lxor (x lsr u) in
   let y = y lxor ((y lsl s) land b) in
   let y = y lxor ((y lsl t) land c) in
   y lxor (y lsr l) *)
