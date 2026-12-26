open Base
open Numtheory

(* well, because I implemented egcd and invmod already, I will also do prime gen :-) *)

type 'a rsa_keypair = { public_key : 'a * 'a; private_key : 'a * 'a }

let create_rsa_keypair (type a) (module D : EuclideanDomain with type t = a) ub
    (randomizer : a -> a) =
  let p = random_prime (module D) ub randomizer in
  let q = random_prime (module D) ub randomizer in
  let open D in
  let n = p * q in
  let et = (p - one) * (q - one) in
  Stdio.printf "p = %s q = %s et = %s\n"
    (Sexp.to_string (D.sexp_of_t p))
    (Sexp.to_string (D.sexp_of_t q))
    (Sexp.to_string (D.sexp_of_t et));
  let e = of_int 3 in
  let d = invmod (module D) e et in
  { public_key = (e, n); private_key = (d, n) }

let rsa_encrypt (type a) (module D : EuclideanDomain with type t = a)
    { public_key = e, n; private_key = _ } m =
  let module G =
    Make
      (D)
      (struct
        type t = D.t

        let x = n
      end) in
  groupexp (module G) m (module D) e

let rsa_decrypt (type a) (module D : EuclideanDomain with type t = a)
    { public_key = _; private_key = d, n } c =
  let module G =
    Make
      (D)
      (struct
        type t = D.t

        let x = n
      end) in
  let r = groupexp (module G) c (module D) d in
  Stdio.printf "%s ** %s = %s\n"
    (Sexp.to_string (D.sexp_of_t c))
    (Sexp.to_string (D.sexp_of_t d))
    (Sexp.to_string (D.sexp_of_t r));
  r

(*
>>> (156333213820 - 52111071273)
104222142547
*)

let%test_unit "rsa encrypt/decrypt (int)" =
  [%test_result: int] ~expect:42
    (let kp =
       create_rsa_keypair (module IntEuclideanDomain) 1_000_000 Random.int
     in
     rsa_decrypt
       (module IntEuclideanDomain)
       kp
       (rsa_encrypt (module IntEuclideanDomain) kp 42))

let run () = Stdio.printf "*** CHALLENGE 39: Implement RSA\n"
