open Bignum
open Base
open Numtheory

type keypair = {
  pub : Bigint.t;
  priv : Bigint.t;
  grp : (module Group with type t = Bigint.t);
}

let create_keypair (g, p) =
  let module M =
    Make
      (BigintDomain)
      (struct
        type t = Bigint.t

        let x = p
      end) in
  let open Bigint.O in
  let a_priv = Bigint.random (Bigint.of_int Int.max_value) % p in
  let a_pub = groupexp_bigint (module M) g a_priv in
  { pub = a_pub; priv = a_priv; grp = (module M) }

let shared_secret kp pubk = groupexp_bigint kp.grp pubk kp.priv

let%test_unit "diffie-hellman key exchange" =
  [%test_result: bool] ~expect:true
    (let params = (Bigint.of_int 5, Bigint.of_int 37) in
     let a_keypair, b_keypair =
       (create_keypair params, create_keypair params)
     in
     Bigint.equal
       (shared_secret a_keypair b_keypair.pub)
       (shared_secret b_keypair a_keypair.pub))

let given_prime =
  Bigint.of_string
    "0xffffffffffffffffc90fdaa22168c234c4c6628b80dc1cd129024e088a67cc74020bbea63b139b22514a08798e3404ddef9519b3cd3a431b302b0a6df25f14374fe1356d6d51c245e485b576625e7ec6f44c42e9a637ed6b0bff5cb6f406b7edee386bfb5a899fa5ae9f24117c4b1fe649286651ece45b3dc2007cb8a163bf0598da48361c55d39a69163fa8fd24cf5f83655d23dca3ad961c62f356208552bb9ed529077096966d670c354e4abc9804f1746c08ca237327fffffffffffffff"

let hash_bigint n (hash_algo : unit -> Cryptokit.hash) =
  n |> Bigint.to_zarith_bigint |> Z.to_bits
  |> String.rstrip ~drop:(Char.equal '\000')
  |> String.rev
  |> fun s ->
  let hash = hash_algo () in
  hash#add_string s;
  hash#result

let%test_unit "diffie-hellman key exchange (real values)" =
  [%test_result: bool] ~expect:true
    (let params = (Bigint.of_int 2, given_prime) in
     let a_keypair, b_keypair =
       (create_keypair params, create_keypair params)
     in
     Bigint.equal
       (shared_secret a_keypair b_keypair.pub)
       (shared_secret b_keypair a_keypair.pub))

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
