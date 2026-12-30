open Base
open Rsa
open Numtheory

let ct_is_even kp n =
  let open Bigint.O in
  Bigint.equal Bigint.zero (rsa_decrypt kp n % Bigint.of_int 2)

let ct_is_even_string kp str = str |> string_to_rsa_num |> ct_is_even kp

let double_ciphertext kp n =
  let open Bigint.O in
  n * groupexp kp.grp (Bigint.of_int 2) kp.dom kp.public_key

let run () =
  Stdio.printf "*** CHALLENGE 46: RSA parity oracle\n";
  let kp =
    create_rsa_keypair
      (module Bigint)
      (let open Bigint.O in
       Bigint.one lsl 512)
      Bigint.random
  in
  let b64str =
    Encoding.from_base64_string
      "VGhhdCdzIHdoeSBJIGZvdW5kIHlvdSBkb24ndCBwbGF5IGFyb3VuZCB3aXRoIHRoZSBGdW5reSBDb2xkIE1lZGluYQ=="
  in
  let k = ref Bigint.zero in
  let ct = ref (rsa_encrypt_string kp (Bytes.to_string b64str)) in
  for i = 0 to 1024 do
    let open Bigint.O in
    ct := double_ciphertext kp !ct;
    let bit = if ct_is_even kp !ct then Bigint.zero else Bigint.one in
    k := (!k lsl 1) + bit;
    Stdio.printf "[%d] %s\n" i (Bigint.to_string !k)
  done;
  let m =
    let open Bigint.O in
    div_upper (module Bigint) (!k * kp.modulus) (Bigint.one lsl 1025)
  in
  Stdio.printf "decrypted: %s vs %s\n" (rsa_num_to_string m)
    (Bytes.to_string b64str);
  assert (
    equal_string
      (String.rstrip (rsa_num_to_string m))
      (String.rstrip (Bytes.to_string b64str)));
  Stdio.printf "🎉 All assertions complete! 🎉\n"
