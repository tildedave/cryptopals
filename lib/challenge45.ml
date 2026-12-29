open Base
open Dsa
open Numtheory

let dsa_params_g_zero = { Dsa.given_dsa_params with g = Bigint.zero }

(* signature is generated with r = 0 -> v = g * (stuff) mod p / q -> g = 0 or 0 mod p -> v = 0 always (hasher is not used) *)
let%test_unit "generate with g = 0 (or g = 0 mod p, same)" =
  let kp = (create_dsa_keypair dsa_params_g_zero) Bigint.random in
  let s = dsa_sign kp "I am a banana" Bigint.random in
  [%test_result: bool] ~expect:true
    (dsa_verify kp { s with msg = "I am not a banana" })

(* signatures for g = 1 mod p are similar,
   let v =
    D.( * )
      (groupexp (module GP) g (module D) u1)
      (groupexp (module GP) pub (module D) u2)
    % p % q

    where u2 = r * (inv s mod q)

    need (pub ** (r * inv s) mod q) = r
    *)

let magic_signature (type a) (kp : a dsa_keypair) (randomizer : a -> a) =
  let z = randomizer kp.params.q in
  let (module D) = kp.params.grp in
  let module GP =
    Make
      (D)
      (struct
        type t = a

        let x = kp.params.p
      end) in
  let open D in
  let r = groupexp (module GP) kp.pub (module D) z % kp.params.q in
  (r, r * invmod_exn (module D) z kp.params.q)

let dsa_params_g_one =
  {
    Dsa.given_dsa_params with
    g =
      (let open Bigint.O in
       Dsa.given_dsa_params.p + Bigint.one);
  }

let%test_unit "generate with g = 1 mod p" =
  let kp = (create_dsa_keypair dsa_params_g_one) Bigint.random in
  let s =
    {
      signature = magic_signature kp Bigint.random;
      msg = "your message here";
      nonce = Bigint.zero;
    }
  in
  [%test_result: bool] ~expect:true (dsa_verify kp { s with msg = "Hi mom" })

let run () =
  Stdio.printf "*** CHALLENGE 45: DSA parameter tampering\n";
  let kp = (create_dsa_keypair dsa_params_g_one) Bigint.random in
  let s =
    {
      signature = magic_signature kp Bigint.random;
      msg = "your message here";
      nonce = Bigint.zero;
    }
  in
  assert (dsa_verify kp { s with msg = "Hello world" });
  assert (dsa_verify kp { s with msg = "Goodbye world" });
  assert (
    dsa_verify kp
      {
        s with
        msg =
          "O, they ruled the solar system Near ten thousand years before 'Til \
           one brave advent'rous spirit Brought that mighty ship to shore.";
      });
  Stdio.printf "🎉 All assertions complete! 🎉\n"
