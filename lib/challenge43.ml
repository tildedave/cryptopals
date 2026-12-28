open Base
open Dsa
open Numtheory

let recover_private_key (type a) (module D : EuclideanDomain with type t = a)
    { params; pub; priv } { msg; signature = r, s; nonce = k } =
  let { p; q; g; hasher } = params in
  let module GQ =
    Make
      (D)
      (struct
        type t = a

        let x = q
      end) in
  let open D in
  GQ.inv r * ((s * k) - hasher msg) % q

let%test_unit "recover_private_key" =
  let kp =
    create_dsa_keypair
      (module Bigint)
      given_dsa_params Bigint.random bigint_sha224_hasher
  in
  let msg =
    {|A Phoenician named Phlebas forgot
About birds and his business—the lot,
Which is no surprise,
Since he’d met his demise
And been left in the ocean to rot.|}
  in
  [%test_result: Bigint.t] ~expect:kp.priv
    (recover_private_key
       (module Bigint)
       kp
       (dsa_sign (module Bigint) kp msg Bigint.random))

let run () = Stdio.printf "*** CHALLENGE 43: DSA key recovery from nonce\n"
