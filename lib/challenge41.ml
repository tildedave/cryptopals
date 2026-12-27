open Base
open Rsa
open Numtheory

let make_keypair () =
  create_rsa_keypair
    (module Bigint)
    (Bigint.of_string
       "1000000000000000000000000000000000000000000000000000000000000000000000")
    Bigint.random

let run () =
  Stdio.printf "*** CHALLENGE 41: Implement unpadded message recovery oracle\n";
  let secret = {|O, the day I heard that, that he was dead!|} in
  let kp = make_keypair () in
  let ciphertext = rsa_encrypt_string kp secret in
  let s =
    let open Bigint.O in
    Bigint.random (kp.modulus - Bigint.of_int 2) + Bigint.of_int 2
  in
  let module M =
    Make
      (Bigint)
      (struct
        type t = Bigint.t

        let x = kp.modulus
      end) in
  let ciphertext_ =
    let open M in
    groupexp_bigint (module M) s (fst kp.public_key) * ciphertext
  in
  let p_ = string_to_rsa_num (rsa_decrypt_string kp ciphertext_) in
  let p =
    let open M in
    p_ * inv s
  in
  let decrypted = rsa_num_to_string p in
  Stdio.printf "secret=%s\ndecrypted=%s\n" secret decrypted;
  assert (equal_string secret decrypted);
  Stdio.printf "🎉 All assertions complete! 🎉\n"
