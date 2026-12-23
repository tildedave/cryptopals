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

let recover_seed ciphertext suffix =
  Sequence.find
    ~f:(fun seed ->
      String.is_suffix ~suffix
        (decrypt ciphertext (keystream (Int32.of_int_exn seed))))
    (Sequence.range 0 65535)

let create_ciphertext seed suffix =
  let text =
    String.of_char_list (List.init (Random.int 20) ~f:(fun _ -> Random.char ()))
    ^ suffix
  in
  encrypt text (keystream seed)

let run () =
  Stdio.printf
    "*** CHALLENGE 24: Create the MT19937 stream cipher and break it ***\n";
  let seed = Random.int 65536 in
  let ciphertext = create_ciphertext (Int32.of_int_exn seed) "AAAAAAAAAA" in
  let seed_ = recover_seed ciphertext "AAAAAAAAAA" in
  assert (Option.is_some seed_);
  assert (equal_int seed (Option.value_exn seed_));
  Stdio.printf "seed=%d seed_=%d" seed (Option.value_exn seed_);
  Stdio.printf "🎉 All assertions complete! 🎉\n"
