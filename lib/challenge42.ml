open Base
open Rsa

let asn1 = "\x30\x21\x30\x09\x06\x05\x2b\x0e\x03\x02\x1a\x05\x00\x04\x14"

let to_hex s =
  String.concat_map s ~f:(fun c -> Printf.sprintf "%02x" (Char.to_int c))

let sign_message msg (kp : Bigint.t rsa_keypair) ~(num_bits : int)
    (make_hash : unit -> Cryptokit.hash) =
  let suffix =
    List.concat
      [
        String.to_list asn1;
        (let hash = make_hash () in
         hash#add_string msg;
         String.to_list hash#result);
      ]
  in
  let needed_digits = (num_bits / 8) - List.length suffix in
  let block =
    List.concat
      [
        [ '\x00'; '\x01' ];
        List.init (needed_digits - 3) ~f:(fun _ -> '\xff');
        [ '\x00' ];
        suffix;
      ]
  in
  ( msg,
    rsa_decrypt
      (module Bigint)
      kp
      (Bigint.of_string ("0x" ^ to_hex @@ String.of_list block)) )

let forge_signature msg ~num_bits (make_hash : unit -> Cryptokit.hash) =
  let suffix =
    List.concat
      [
        String.to_list asn1;
        (let hash = make_hash () in
         hash#add_string msg;
         String.to_list hash#result);
      ]
  in
  let needed_digits = (num_bits / 8) - List.length suffix in
  let block =
    List.concat
      [
        [ '\x00'; '\x01'; '\xFF'; '\x00' ];
        suffix;
        List.init (needed_digits - 4) ~f:(fun _ -> '\x00');
      ]
  in
  Stdio.printf "block hex: %s\n" ("0x" ^ to_hex @@ String.of_list block);
  let block_as_num = Bigint.of_string ("0x" ^ to_hex @@ String.of_list block) in
  (* must find a number with block_as_num prefix where it is a cube root *)
  (* we have... some number of bits to work with *)
  let result =
    Bigint.of_zarith_bigint @@ Z.root (Bigint.to_zarith_bigint block_as_num) 3
  in
  ( msg,
    let open Bigint.O in
    result + Bigint.one )

let verify_signature_bugged (msg, signature) (kp : Bigint.t rsa_keypair)
    ~hash_bits (make_hash : unit -> Cryptokit.hash) =
  let block = rsa_encrypt (module Bigint) kp signature in
  let str = Bigint.Hex.to_string block in
  (* here is where we are lazy and not verify the block size *)
  let open Option.Let_syntax in
  let%bind pos = String.substr_index str ~pattern:(to_hex asn1) in
  let hash_val =
    String.sub ~pos:(pos + String.length (to_hex asn1)) ~len:(hash_bits / 4) str
  in
  let hash = make_hash () in
  hash#add_string msg;
  if equal_string (to_hex hash#result) hash_val then Some true else None

let%test_unit "forge_signature" =
  [%test_result: bool option] ~expect:(Some true)
    (let num_bits = 512 in
     let kp =
       create_rsa_keypair
         (module Bigint)
         (let open Bigint.O in
          Bigint.of_int 2 lsl num_bits)
         Bigint.random
     in
     let make_hash = (Cryptokit.Hash.sha1 [@alert "-crypto"]) in
     "hi mom" |> fun m ->
     forge_signature m ~num_bits:(num_bits * 2) make_hash |> fun m ->
     verify_signature_bugged m kp ~hash_bits:160 make_hash)

let%test_unit "sign and verify" =
  [%test_result: bool option] ~expect:(Some true)
    (let num_bits = 512 in
     let kp =
       create_rsa_keypair
         (module Bigint)
         (let open Bigint.O in
          Bigint.of_int 2 lsl num_bits)
         Bigint.random
     in
     let make_hash = (Cryptokit.Hash.sha1 [@alert "-crypto"]) in
     ("hi mom" |> fun m -> sign_message m kp ~num_bits:(num_bits * 2) make_hash)
     |> fun m -> verify_signature_bugged m kp ~hash_bits:160 make_hash)

let run () =
  Stdio.printf "*** CHALLENGE 41: Implement Bleichenbacher's e=3 RSA Attack\n";
  let num_bits = 1024 in
  let kp =
    create_rsa_keypair
      (module Bigint)
      (let open Bigint.O in
       Bigint.of_int 2 lsl 512)
      Bigint.random
  in
  let make_hash = (Cryptokit.Hash.sha1 [@alert "-crypto"]) in
  let _, valid_signature = sign_message "hi mom" kp ~num_bits make_hash in
  assert (
    Option.is_some
      (verify_signature_bugged
         ("hi mom", valid_signature)
         kp ~hash_bits:160 make_hash));
  Stdio.printf "verified correct signature ✅\n";
  (let open Option.Monad_infix in
   assert (
     Option.is_some
       ( "hi mom" |> fun m ->
         forge_signature m ~num_bits make_hash |> fun m ->
         Stdio.printf "forged %s\n" (Bigint.to_string (snd m));
         Stdio.printf "hex powers to %s\n"
           (Bigint.Hex.to_string
           @@
           let open Bigint.O in
           snd m ** Bigint.of_int 3);
         verify_signature_bugged m kp ~hash_bits:160 make_hash )));
  Stdio.printf "verified forged signature 😱\n";
  Stdio.printf "🎉 All assertions complete! 🎉\n"
