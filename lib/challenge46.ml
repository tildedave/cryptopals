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
  let lo, hi = (ref Bigint.zero, ref kp.modulus) in
  let ct = ref (rsa_encrypt_string kp (Bytes.to_string b64str)) in
  for i = 0 to 1024 do
    (* 1024 = log2 modulus size *)
    (let open Bigint.O in
     ct := double_ciphertext kp !ct;
     if ct_is_even kp !ct then
       (* did not wrap the ciphertext, so high decreases *)
       hi := (!lo + !hi) / Bigint.of_int 2
     else lo := (!lo + !hi) / Bigint.of_int 2);
    if i > 900 || equal_int 0 (i % 10) then
      Stdio.printf "[%d] %s\n" i (rsa_num_to_string !hi)
  done
