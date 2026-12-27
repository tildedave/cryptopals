open Base
open Rsa

let make_keypair () =
  create_rsa_keypair
    (module Bigint)
    (Bigint.of_string
       "1000000000000000000000000000000000000000000000000000000000000000000000")
    Bigint.random

let cube_root x = Bigint.of_zarith_bigint (Z.root (Bigint.to_zarith_bigint x) 3)

let run () =
  Stdio.printf "*** CHALLENGE 40: Implement an E=3 RSA Broadcast attack\n";
  let secret = {|Circumambulate the city of a dreamy Sabbath afternoon|} in
  let k1, k2, k3 = (make_keypair (), make_keypair (), make_keypair ()) in
  let x =
    Numtheory.crt_inductive
      (module Bigint)
      [
        (rsa_encrypt_string k1 secret, k1.modulus);
        (rsa_encrypt_string k2 secret, k2.modulus);
        (rsa_encrypt_string k3 secret, k3.modulus);
      ]
  in
  (* find cube root of x ... *)
  let decrypted = rsa_num_to_string (cube_root x) in
  Stdio.printf "secret=%s\ndecrypted=%s\n" secret decrypted;
  assert (equal_string secret decrypted);
  Stdio.printf "🎉 All assertions complete! 🎉\n"
