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
  let needed_digits = (num_bits / 16) - List.length suffix in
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

let%test_unit "sign and verify" =
  [%test_result: bool option] ~expect:(Some true)
    (let num_bits = 1024 in
     let kp =
       create_rsa_keypair
         (module Bigint)
         (let open Bigint.O in
          Bigint.of_int 2 ** Bigint.of_int num_bits)
         Bigint.random
     in
     let make_hash = Cryptokit.Hash.sha224 in
     ("hi mom" |> fun m -> sign_message m kp ~num_bits make_hash) |> fun m ->
     verify_signature_bugged m kp ~hash_bits:224 make_hash)
