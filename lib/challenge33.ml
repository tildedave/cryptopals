open Bignum
open Base
open Numtheory
open Dh

let run () =
  Stdio.printf "*** CHALLENGE 33: Implement Diffie-Hellman ***\n";
  let params = (Bigint.of_int 2, given_prime) in
  let a_keypair, b_keypair = (create_keypair params, create_keypair params) in
  assert (
    Bigint.equal
      (shared_secret a_keypair b_keypair.pub)
      (shared_secret b_keypair a_keypair.pub));
  Stdio.printf "Shared secret = %s\n"
    (Bigint.to_string (shared_secret a_keypair b_keypair.pub));
  Stdio.printf "🎉 All assertions complete! 🎉\n"
