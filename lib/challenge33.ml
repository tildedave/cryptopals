open Bignum
open Base

type keypair = { pub : Bigint.t; priv : Bigint.t }

module type Domain = sig
  type t

  val one : t
  val zero : t
  val ( * ) : t -> t -> t
  val ( + ) : t -> t -> t
  val ( - ) : t -> t -> t
  val divmod : t -> t -> t * t
  val is_equal : t -> t -> bool
end

let euclid_extended (type a) (module D : Domain with type t = a) (u : a) (v : a)
    =
  let u_vec = [| D.one; D.zero; u |] in
  let v_vec = [| D.zero; D.one; v |] in
  while not (D.is_equal v_vec.(2) D.zero) do
    let q, _ = D.divmod u_vec.(2) v_vec.(2) in
    let t_vec =
      Array.init 3 ~f:(fun n -> D.( - ) u_vec.(n) (D.( * ) q v_vec.(n)))
    in
    u_vec.(0) <- v_vec.(0);
    u_vec.(1) <- v_vec.(1);
    u_vec.(2) <- v_vec.(2);
    v_vec.(0) <- t_vec.(0);
    v_vec.(1) <- t_vec.(1);
    v_vec.(2) <- t_vec.(2)
  done;
  (u_vec.(0), u_vec.(1), u_vec.(2))

module IntDomain : Domain with type t = int = struct
  type t = int

  let one = 1
  let zero = 0
  let ( * ) = Int.( * )
  let ( + ) = Int.( + )
  let ( - ) = Int.( - )
  let divmod a b = (a / b, a % b)
  let is_equal = equal_int
end

module BigIntDomain : Domain with type t = Bigint.t = struct
  type t = Bigint.t

  let one = Bigint.one
  let zero = Bigint.zero
  let ( * ) = Bigint.( * )
  let ( + ) = Bigint.( + )
  let ( - ) = Bigint.( - )

  let divmod a b =
    let open Bigint.O in
    (a / b, a % b)

  let is_equal = Bigint.equal
end

let%test_unit "euclid extended with bigints" =
  [%test_result: int * int * int] ~expect:(337, -571, 34)
    ( euclid_extended
        (module BigIntDomain)
        (Bigint.of_int 40902) (Bigint.of_int 24140)
    |> fun (a, b, c) ->
      (Bigint.to_int_exn a, Bigint.to_int_exn b, Bigint.to_int_exn c) )

let%test_unit "euclid extended with ints" =
  [%test_result: int * int * int] ~expect:(337, -571, 34)
    (euclid_extended (module IntDomain) 40902 24140)

module type Group = sig
  type t

  val one : t
  val mult : t -> t -> t
  val inv : t -> t
end

module type Prime = sig
  val p : Bigint.t
end

module Make (P : Prime) : Group with type t = Bigint.t = struct
  type t = Bigint.t

  let one = Bigint.one

  let mult a b =
    let open Bigint.O in
    a * b % P.p

  let inv a =
    (* find ax + by = 1 using euclid extended *)
    let x, y, g = euclid_extended (module BigIntDomain) a P.p in
    if not (Bigint.equal g Bigint.one) then
      Printf.failwithf "%s did not have an inverse mod %s"
        (Sexp.to_string ([%sexp_of: Bigint.t] a))
        (Sexp.to_string ([%sexp_of: Bigint.t] P.p))
        ()
    else
      (* ax + bp = 1 --> ax = 1 mod p -> x is the inverse *)
      x
end

module PrimesMod7 = Make (struct
  let p = Bigint.of_int 7
end)

let%test_unit "prime group" =
  [%test_result: Bigint.t] ~expect:(Bigint.of_int 3)
    (let module M = Make (struct
       let p = Bigint.of_int 7
     end) in
     M.inv (Bigint.of_int 5))

let modexp (module M : Group) a b p = 1

(* let create_keypair (g, p) =
  let open Bigint.O in
  let a_priv = Bigint.random (Bigint.of_int Int.max_value) % p in
  let a_pub = modexp g a_priv p in
  { pub = a_pub; priv = a_priv } *)
