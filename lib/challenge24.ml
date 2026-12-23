open Mt19937
open Base

let int16_seed seed = Int32.( land ) seed 0x0000FFFFl

let unpack i =
  let open Int32.O in
  Sequence.of_list [ i; i lsr 2; i lsr 4; i lsr 6 ] (* 8 bits *)
  |> Sequence.map ~f:(Int32.( land ) 0xFFl)
  |> Sequence.map ~f:Int32.to_int_exn

let keystream seed =
  Sequence.concat_map ~f:unpack (rand_sequence (initialize_state seed))

let encrypt s ks =
  Sequence.zip (String.to_sequence s) ks
  |> Sequence.map ~f:(fun (ch, k) -> Char.to_int ch lxor k)
  |> Sequence.map ~f:Char.of_int_exn
  |> String.of_sequence

let decrypt = encrypt

let%test_unit "decrypt/encrypt" =
  let text = "For I have known them all already, known them all" in
  let make_ks = fun () -> keystream Int32.zero in
  [%test_result: string] ~expect:text
    (decrypt (encrypt text (make_ks ())) (make_ks ()))

(* let%test_unit "keystream" =
  [%test_result: int list] ~expect:[]
    (Sequence.to_list (Sequence.take (keystream Int32.zero) 10)) *)

(* seems like the intention is brute force given 16 bit seed *)

(* let recover_seed ciphertext ending = *)

let run () =
  Stdio.printf
    "*** CHALLENGE 24: Create the MT19937 stream cipher and break it ***\n"
