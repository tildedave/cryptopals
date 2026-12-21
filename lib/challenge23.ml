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
  (* l = 0 -> y = 0, can't recover x *)
  Int32.( lxor ) y (Int32.( lsr ) y l)
(* let result = ref Int32.zero in
  for i = 31 downto 0 do
    let is_set =
      if i > 31 - l then is_bit_set y i
      else Stdlib.Bool.logxor (is_bit_set y i) (is_bit_set y (i + l))
    in
    if is_set then
      let open Int32.O in
      result := !result lor (Int32.one lsl i)
  done;
  !result *)

let%test_unit "unlsl" =
  [%test_result: int32]
    (unlsr (Int32.( lxor ) 0x0423FFEFl (Int32.( lsr ) 0x0423FFEFl 16)) 16)
    ~expect:0x0423FFEFl
(*
expected: 0x0423FFEFl
got: 0x0423FBCCl
*)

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
