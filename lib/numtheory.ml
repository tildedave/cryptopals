open Base
open With_return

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

module type EuclideanDomain = sig
  include Ring

  val divmod : t -> t -> t * t
  val is_negative : t -> bool (* I need this to ensure invmod is positive *)
end

let euclid_extended (type a) (module D : EuclideanDomain with type t = a)
    (u : a) (v : a) =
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

module IntEuclideanDomain : EuclideanDomain with type t = int = struct
  include IntRing

  let divmod a b = (a / b, a % b)
  let is_negative a = a < 0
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

module BigintEuclideanDomain : EuclideanDomain with type t = Bigint.t = struct
  include BigintRing

  let divmod a b =
    let open Bigint.O in
    (a / b, a % b)

  let is_negative a =
    let open Bigint.O in
    a < Bigint.zero
end

let%test_unit "euclid extended with bigints" =
  [%test_result: int * int * int] ~expect:(337, -571, 34)
    ( euclid_extended
        (module BigintEuclideanDomain)
        (Bigint.of_int 40902) (Bigint.of_int 24140)
    |> fun (a, b, c) ->
      (Bigint.to_int_exn a, Bigint.to_int_exn b, Bigint.to_int_exn c) )

let%test_unit "euclid extended with ints" =
  [%test_result: int * int * int] ~expect:(337, -571, 34)
    (euclid_extended (module IntEuclideanDomain) 40902 24140)

module type Group = sig
  type t

  val one : t
  val ( * ) : t -> t -> t
  val inv : t -> t
end

module type Param = sig
  type t

  val x : t
end

exception NoInverse

let invmod (type a) (module D : EuclideanDomain with type t = a) a n =
  (* find ax + by = 1 using euclid extended *)
  let x, y, g = euclid_extended (module D) a n in
  if not (D.is_equal g D.one) then
    (* Printf.failwithf "%s did not have an inverse mod %s"
      (Sexp.to_string (D.sexp_of_t a))
      (Sexp.to_string (D.sexp_of_t n))
      (); *)
    None
  else if
    (* ax + bn = 1 --> ax = 1 mod n -> x is the inverse *)
    D.is_negative x
  then
    let open D in
    Some (x + n)
  else Some x

let invmod_exn (type a) (module D : EuclideanDomain with type t = a) a n =
  match invmod (module D) a n with Some n -> n | None -> raise NoInverse

module Make (D : EuclideanDomain) (P : Param with type t = D.t) :
  Group with type t = D.t = struct
  type t = D.t

  let one = D.one

  let ( * ) a b =
    let open D in
    let _, r = divmod (a * b) P.x in
    r

  let inv a = invmod_exn (module D) a P.x
end

(* prime given to us by the gods of random_prime ((2 ** 128) - 1) in Sagemath *)
let%test_unit "prime group" =
  [%test_result: Bigint.t]
    ~expect:(Bigint.of_string "49882191771321563769117248134500982314")
    (let module M =
       Make
         (BigintEuclideanDomain)
         (struct
           type t = Bigint.t

           let x = Bigint.of_string "249410958856607818845586240672504911569"
         end) in
     M.inv (Bigint.of_int 5))

let is_even (type a) (module D : EuclideanDomain with type t = a) n =
  let open D in
  is_equal (snd (divmod n (of_int 2))) zero

let groupexp (type a) (module G : Group with type t = a) g (type b)
    (module D : EuclideanDomain with type t = b) n =
  let open D in
  assert (not (is_negative n));
  let y = ref G.one in
  if is_equal n zero then !y
  else
    let z = ref g in
    let n_ = ref n in
    while not (is_equal !n_ zero) do
      if not (is_even (module D) !n_) then y := G.( * ) !z !y;
      n_ := fst (divmod !n_ (of_int 2));
      z := G.( * ) !z !z
    done;
    !y

let groupexp_int (type a) (module G : Group with type t = a) g n =
  groupexp (module G) g (module IntEuclideanDomain) n

let groupexp_bigint (type a) (module G : Group with type t = a) g n =
  groupexp (module G) g (module BigintEuclideanDomain) n

let factor_powers_of_two (type a) (module D : EuclideanDomain with type t = a) n
    =
  let open D in
  let s, d, flag = (ref zero, ref n, ref true) in
  while !flag do
    let d_, m = divmod !d (of_int 2) in
    if not (is_equal m zero) then flag := false
    else (
      d := d_;
      s := !s + one)
  done;
  (!s, !d)

let%test_unit "factor_powers_of_two" =
  [%test_result: int * int] ~expect:(8, 7)
    (factor_powers_of_two (module IntEuclideanDomain) 1792)

let%test_unit "factor_powers_of_two" =
  [%test_result: int * int] ~expect:(0, 13)
    (factor_powers_of_two (module IntEuclideanDomain) 13)

let%test_unit "factor_powers_of_two" =
  [%test_result: int * int] ~expect:(2, 3)
    (factor_powers_of_two (module IntEuclideanDomain) 12)

(* Miller-Rabin (from Wikipedia) *)
let is_probable_prime (type a) (module D : EuclideanDomain with type t = a)
    ?(k = 10) ~(randomizer : a -> a) (n : a) =
  (* miller-rabin assumes the input is odd *)
  if is_even (module D) n then false
  else
    let open D in
    let module G =
      Make
        (D)
        (struct
          type t = a

          let x = n
        end) in
    let s, d = factor_powers_of_two (module D) (n - one) in
    let flag = ref true in
    with_return (fun r ->
        for i = 0 to k do
          let a = of_int 2 + randomizer (n - of_int 4) in
          let x = ref (groupexp (module G) a (module D) d) in
          let i = ref zero in
          let y = ref zero in
          while (not (is_equal !i s)) && !flag do
            y := groupexp (module G) !x (module D) (of_int 2);
            if
              is_equal !y one
              && (not (is_equal !x one))
              && not (is_equal !x (n - one))
            then r.return false;
            x := !y;
            i := !i + one
          done;
          if not (is_equal !y one) then r.return false
        done;
        r.return true)

let%test_unit "is_probable_prime" =
  [%test_result: int list]
    ~expect:
      [
        150107;
        150131;
        150151;
        150169;
        150193;
        150197;
        150203;
        150209;
        150211;
        150217;
        150221;
        150223;
        150239;
        150247;
        150287;
        150299;
      ]
    (List.filter
       ~f:(is_probable_prime (module IntEuclideanDomain) ~randomizer:Random.int)
       (List.range 150100 150300))

let%test_unit "is_probable_prime" =
  [%test_result: bool] ~expect:false
    (is_probable_prime (module IntEuclideanDomain) 2349 ~randomizer:Random.int)

let random_prime (type a) (module D : EuclideanDomain with type t = a) x
    (randomizer : a -> a) =
  let rec try_prime () =
    let open D in
    let p = randomizer x in
    let _, m = divmod p (of_int 2) in
    if is_equal m zero then try_prime ()
    else if is_probable_prime (module D) p ~randomizer then p
    else try_prime ()
  in
  try_prime ()

let crt_inductive (type a) (module D : EuclideanDomain with type t = a) l =
  match l with
  | [] -> failwith "invalid"
  | (x1, m1) :: tl ->
      List.fold
        ~f:(fun (m, x) (xi, mi) ->
          let open D in
          let u, v, g = euclid_extended (module D) m mi in
          if is_equal g one then
            let xnext = (u * m * xi) + (v * mi * x) in
            let mnext = m * mi in
            (mnext, snd (divmod xnext mnext))
          else
            Printf.failwithf "moduli were not coprime: %s * %s + %s * %s = %s"
              (Sexp.to_string (sexp_of_t u))
              (Sexp.to_string (sexp_of_t m))
              (Sexp.to_string (sexp_of_t v))
              (Sexp.to_string (sexp_of_t mi))
              (Sexp.to_string (sexp_of_t g))
              ())
        ~init:(m1, x1) tl
      |> snd

let%test_unit "crt_inductive" =
  [%test_result: int] ~expect:23
    (crt_inductive (module IntEuclideanDomain) [ (2, 3); (3, 5); (2, 7) ])
