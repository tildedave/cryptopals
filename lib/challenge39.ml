open Base
open Rsa

let run () =
  Stdio.printf "*** CHALLENGE 39: Implement RSA\n";
  let kp =
    create_rsa_keypair
      (module Bigint)
      (Bigint.of_string "1000000000000000000000000000000000000000000000000000")
      Bigint.random
  in
  assert (
    equal_string
      (rsa_decrypt_string kp
         (rsa_encrypt_string kp {|~🎉🎉 Cryptopals Christmas 🎉🎉~|}))
      {|~🎉🎉 Cryptopals Christmas 🎉🎉~|});
  Stdio.printf "🎉 All assertions complete! 🎉\n"
