open Base
open Numtheory

(* well, because I implemented egcd and invmod already, I will also do prime gen :-) *)

type 'a rsa_keypair = {
  public_key : 'a * 'a;
  private_key : 'a * 'a;
  modulus : 'a;
}

let rec create_rsa_keypair : type a.
    (module EuclideanDomain with type t = a) -> a -> (a -> a) -> a rsa_keypair =
 fun (module D) ub randomizer ->
  let p = random_prime (module D) ub randomizer in
  let q = random_prime (module D) ub randomizer in
  let open D in
  let n = p * q in
  let et = (p - one) * (q - one) in
  let e = of_int 3 in
  match invmod (module D) e et with
  | Some d -> { public_key = (e, n); private_key = (d, n); modulus = n }
  | None -> create_rsa_keypair (module D) ub randomizer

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
    (let kp = create_rsa_keypair (module IntEuclideanDomain) 2000 Random.int in
     rsa_decrypt
       (module IntEuclideanDomain)
       kp
       (rsa_encrypt (module IntEuclideanDomain) kp 42))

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

let rsa_encrypt_string kp s =
  s |> String.concat_map ~f:(fun ch -> Printf.sprintf "%02x" (Char.to_int ch))
  |> fun s ->
  Bigint.of_string ("0x" ^ s)
  |> (fun n ->
  if Bigint.( < ) n kp.modulus then n
  else
    Printf.failwithf "string to encrypt (%s) was not < modulus (%s)"
      (Bigint.to_string n)
      (Bigint.to_string kp.modulus)
      ())
  |> rsa_encrypt (module BigintEuclideanDomain) kp

(* now we have a string in hex-ish notation, need to convert each Char back to the string *)
let rsa_decrypt_string kp n =
  n
  |> rsa_decrypt (module BigintEuclideanDomain) kp
  |> Bigint.Hex.to_string
  |> String.chop_prefix_exn ~prefix:"0x"
  |> (fun s -> if equal_int 0 (String.length s % 2) then s else "0" ^ s)
  |> String.to_list |> List.chunks_of ~length:2
  |> List.map ~f:(fun cl ->
      match cl with
      | [ c1; c2 ] ->
          (Char.get_hex_digit_exn c1 * 16) + Char.get_hex_digit_exn c2
      | _ -> failwith "impossible")
  |> List.map ~f:Char.of_int_exn
  |> String.of_list

(* modulo n means any string we encrypt has to be < the modulus *)
let%test_unit "rsa encrypt/decrypt strings" =
  [%test_result: string] ~expect:{|This is a short string.|}
    (let kp =
       create_rsa_keypair
         (module BigintEuclideanDomain)
         (Bigint.of_string "1000000000000000000000000000000000000000000000000")
         Bigint.random
     in
     rsa_decrypt_string kp (rsa_encrypt_string kp {|This is a short string.|}))

let run () =
  Stdio.printf "*** CHALLENGE 39: Implement RSA\n";
  let kp =
    create_rsa_keypair
      (module BigintEuclideanDomain)
      (Bigint.of_string "1000000000000000000000000000000000000000000000000000")
      Bigint.random
  in
  assert (
    equal_string
      (rsa_decrypt_string kp
         (rsa_encrypt_string kp {|~🎉🎉 Cryptopals Christmas 🎉🎉~|}))
      {|~🎉🎉 Cryptopals Christmas 🎉🎉~|});
  Stdio.printf "🎉 All assertions complete! 🎉\n"
