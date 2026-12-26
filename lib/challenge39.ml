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
  let e = of_int 3 in
  let d = invmod (module D) e et in
  (* Stdio.printf "p = %s q = %s et = %s e = %s d = %s\n"
    (Sexp.to_string (D.sexp_of_t p))
    (Sexp.to_string (D.sexp_of_t q))
    (Sexp.to_string (D.sexp_of_t et))
    (Sexp.to_string (D.sexp_of_t e))
    (Sexp.to_string (D.sexp_of_t d)); *)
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

(* we have a bug with modexp

>>> pow(74088, 104222142547, 156334236349)
42
>>> 110405283526
110405283526
>>> 156334236349
156334236349

OK this is just intermediate truncation.  int module considered harmful always

*)

let rsa_decrypt (type a) (module D : EuclideanDomain with type t = a)
    { public_key = _; private_key = d, n } c =
  let module G =
    Make
      (D)
      (struct
        type t = D.t

        let x = n
      end) in
  groupexp (module G) c (module D) d
(* in
  Stdio.printf "%s ** %s mod %s = %s\n"
    (Sexp.to_string (D.sexp_of_t c))
    (Sexp.to_string (D.sexp_of_t d))
    (Sexp.to_string (D.sexp_of_t n))
    (Sexp.to_string (D.sexp_of_t r));
  r *)

let%test_unit "rsa encrypt/decrypt (small numbers)" =
  [%test_result: int] ~expect:42
    (let kp =
       create_rsa_keypair
         (module BigintEuclideanDomain)
         (Bigint.of_int 1_000_000) Bigint.random
     in
     Bigint.to_int_exn
       (rsa_decrypt
          (module BigintEuclideanDomain)
          kp
          (rsa_encrypt (module BigintEuclideanDomain) kp (Bigint.of_int 42))))

let%test_unit "rsa encrypt/decrypt (big numbers)" =
  [%test_result: int] ~expect:42
    (let kp =
       create_rsa_keypair
         (module BigintEuclideanDomain)
         (Bigint.of_string "1000000000000000000000000000000")
         Bigint.random
     in
     Bigint.to_int_exn
       (rsa_decrypt
          (module BigintEuclideanDomain)
          kp
          (rsa_encrypt (module BigintEuclideanDomain) kp (Bigint.of_int 42))))

let run () = Stdio.printf "*** CHALLENGE 39: Implement RSA\n"
