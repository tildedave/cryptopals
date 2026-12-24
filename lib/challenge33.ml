open Bignum
open Base

module type Ring = sig
  type t [@@deriving sexp_of]

  val one : t
  val zero : t
  val ( * ) : t -> t -> t
  val ( + ) : t -> t -> t
  val ( - ) : t -> t -> t
  val is_equal : t -> t -> bool
  val of_int : int -> t
end

module type Domain = sig
  include Ring

  val divmod : t -> t -> t * t
end

let euclid_extended (type a) (module D : Domain with type t = a) (u : a) (v : a)
    =
  let open D in
  let u_vec = [| one; zero; u |] in
  let v_vec = [| zero; one; v |] in
  while not (is_equal v_vec.(2) zero) do
    let q, _ = divmod u_vec.(2) v_vec.(2) in
    let t_vec = Array.init 3 ~f:(fun n -> u_vec.(n) - (q * v_vec.(n))) in
    u_vec.(0) <- v_vec.(0);
    u_vec.(1) <- v_vec.(1);
    u_vec.(2) <- v_vec.(2);
    v_vec.(0) <- t_vec.(0);
    v_vec.(1) <- t_vec.(1);
    v_vec.(2) <- t_vec.(2)
  done;
  (u_vec.(0), u_vec.(1), u_vec.(2))

module IntRing : Ring with type t = int = struct
  type t = int

  let one = 1
  let zero = 0
  let ( * ) = Int.( * )
  let ( + ) = Int.( + )
  let ( - ) = Int.( - )
  let is_equal = equal_int
  let sexp_of_t = sexp_of_int
  let of_int = Fn.id
end

module IntDomain : Domain with type t = int = struct
  include IntRing

  let divmod a b = (a / b, a % b)
end

module BigintRing : Ring with type t = Bigint.t = struct
  type t = Bigint.t

  let one = Bigint.one
  let zero = Bigint.zero
  let ( * ) = Bigint.( * )
  let ( + ) = Bigint.( + )
  let ( - ) = Bigint.( - )
  let is_equal = Bigint.equal
  let sexp_of_t = Bigint.sexp_of_t
  let of_int = Bigint.of_int_exn
end

module BigintDomain : Domain with type t = Bigint.t = struct
  include BigintRing

  let divmod a b =
    let open Bigint.O in
    (a / b, a % b)
end

let%test_unit "euclid extended with bigints" =
  [%test_result: int * int * int] ~expect:(337, -571, 34)
    ( euclid_extended
        (module BigintDomain)
        (Bigint.of_int 40902) (Bigint.of_int 24140)
    |> fun (a, b, c) ->
      (Bigint.to_int_exn a, Bigint.to_int_exn b, Bigint.to_int_exn c) )

let%test_unit "euclid extended with ints" =
  [%test_result: int * int * int] ~expect:(337, -571, 34)
    (euclid_extended (module IntDomain) 40902 24140)

module type Group = sig
  type t

  val one : t
  val ( * ) : t -> t -> t
  val inv : t -> t
end

module type Prime = sig
  type t

  val p : t
end

(* I could make this even more generic and take a Domain as an arg, would
   require either ditching the sexp_of or making it more generic *)
module Make (D : Domain) (P : Prime with type t = D.t) :
  Group with type t = D.t = struct
  type t = D.t

  let one = D.one

  let ( * ) a b =
    let open D in
    let _, r = divmod (a * b) P.p in
    r

  let inv a =
    (* find ax + by = 1 using euclid extended *)
    let x, y, g = euclid_extended (module D) a P.p in
    if not (D.is_equal g D.one) then
      Printf.failwithf "%s did not have an inverse mod %s"
        (Sexp.to_string (D.sexp_of_t a))
        (Sexp.to_string (D.sexp_of_t P.p))
        ()
    else
      (* ax + bp = 1 --> ax = 1 mod p -> x is the inverse *)
      x
end

(* prime given to us by the gods of random_prime ((2 ** 128) - 1) in Sagemath *)
let%test_unit "prime group" =
  [%test_result: Bigint.t]
    ~expect:(Bigint.of_string "49882191771321563769117248134500982314")
    (let module M =
       Make
         (BigintDomain)
         (struct
           type t = Bigint.t

           let p = Bigint.of_string "249410958856607818845586240672504911569"
         end) in
     M.inv (Bigint.of_int 5))

let groupexp (type a) (module G : Group with type t = a) g (type b)
    (module D : Domain with type t = b) n =
  let y = ref G.one in
  let two = D.( + ) D.one D.one in
  if D.is_equal n D.zero then !y
  else
    let z = ref g in
    let n_ = ref n in
    while not (D.is_equal !n_ D.zero) do
      let n_div_2, n_mod_2 = D.divmod !n_ two in
      if D.is_equal n_mod_2 D.one then y := G.( * ) !z !y;
      n_ := n_div_2;
      z := G.( * ) !z !z
    done;
    !y

let groupexp_int (type a) (module G : Group with type t = a) g n =
  groupexp (module G) g (module IntDomain) n

let groupexp_bigint (type a) (module G : Group with type t = a) g n =
  groupexp (module G) g (module BigintDomain) n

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

        let p = p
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
