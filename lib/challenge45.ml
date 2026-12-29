open Base
open Dsa

let dsa_params_g_zero = { Dsa.given_dsa_params with g = Bigint.zero }

(* signature is generated with r = 0 - v = g * (stuff) mod p / q -> g = 0 or 0 mod p -> v = 0 always (hasher is not used) *)
let%test_unit "generate with g = 0 (or g = 0 mod p, same)" =
  let kp = (create_dsa_keypair dsa_params_g_zero) Bigint.random in
  let s = dsa_sign kp "I am a banana" Bigint.random in
  [%test_result: bool] ~expect:true
    (dsa_verify kp { s with msg = "I am not a banana" })

let run () = Stdio.printf "*** CHALLENGE 45: DSA parameter tampering\n"
