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
  let needed_digits = (num_bits / 4) - List.length suffix in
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
  let needed_digits = (num_bits / 4) - List.length suffix in
  let block =
    List.concat
      [
        [ '\x00'; '\x01'; '\xFF'; '\x00' ];
        suffix;
        List.init (needed_digits - 4) ~f:(fun _ -> '\x00');
      ]
  in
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
    (let num_bits = 1024 in
     let kp =
       create_rsa_keypair
         (module Bigint)
         (let open Bigint.O in
          Bigint.of_int 2 ** Bigint.of_int num_bits)
         Bigint.random
     in
     let make_hash = (Cryptokit.Hash.sha1 [@alert "-crypto"]) in
     "hi mom" |> fun m ->
     forge_signature m ~num_bits make_hash |> fun m ->
     verify_signature_bugged m kp ~hash_bits:160 make_hash)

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
     let make_hash = (Cryptokit.Hash.sha1 [@alert "-crypto"]) in
     ("hi mom" |> fun m -> sign_message m kp ~num_bits make_hash) |> fun m ->
     verify_signature_bugged m kp ~hash_bits:160 make_hash)

(* attack:
        00: 1 byte
        ASN.1: 15 bytes
        HASH: 160 bits of SHA1 (20 bytes)
        ---
        total 36 bytes long  (we'll use the same values here)

        1024 bits - 128 bytes

        D = numeric value of these bytes together (00 ASN.1 HASH)  (00 doesn't matter)
        N = 2^288 - D (same for me)

        2^3057 - 2^2360 + D * 2^2072 + garbage

        3057 = 3072 - 15 -> same 15 factor for me.  1024 - 15 = 1009, so 2^1009.

        The number of Fs seems somewhat arbitrary for the attack.  We can just
        put 1 block or whatever.

        OK, for my sanity I would like to keep aligning the block with 4s.

        Bit positions:

        1010 to 1024 --> leading 0s             | Value 0
        996 to 1009 --> 1FFF    | 2^1010 - 2^997  (14 bits) FF F
        708 to 995 -- 00 + ASN.1 + HASH          | D * 2^708
        rest -> garbage

        OK, I suppose I could validate this numerically.  (with garbage = 0)
*)
(*
let hi_mom_sha1 =
  let hash = (Cryptokit.Hash.sha1 () [@alert "-crypto"]) in
  hash#add_string "hi mom";
  hash#result


let hi_mom_block = "\x00" ^ asn1 ^ hi_mom_sha1

let _ =
  Stdio.printf "block: %s %d\n" (to_hex hi_mom_block)
    (String.length (to_hex hi_mom_block))

let _ =
  Stdio.printf "string --> %s\n"
    ("0x" ^ to_hex
    @@ String.pad_right ~char:'\x00' ~len:128 ("\x00\x01\xFF\xFF" ^ hi_mom_block)
    )

let _ =
  Stdio.printf "expected --> %s\n"
  @@ Bigint.Hex.to_string
       (let d = Bigint.of_string ("0x" ^ to_hex hi_mom_block) in
        let open Bigint.O in
        (Bigint.one lsl 1010) - (Bigint.one lsl 997) + (d lsl 708))

let%test_unit "validate improper signature as number" =
  [%test_result: Bigint.t]
    ~expect:
      (let d = Bigint.of_string ("0x" ^ to_hex hi_mom_block) in
       let two = Bigint.of_int 2 in
       let open Bigint.O in
       (two ** Bigint.of_int 1010)
       - (two ** Bigint.of_int 1001)
       + (d * (two ** Bigint.of_int 711)))
    (let prefix = "\x00\x01\xFF\xFF" in
     Bigint.of_string
       ("0x" ^ to_hex
       @@ String.pad_right ~char:'\x00' ~len:128 (prefix ^ hi_mom_block))) *)
