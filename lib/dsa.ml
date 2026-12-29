open Base
open Numtheory

type 'a dsa_params = {
  p : 'a;
  q : 'a;
  g : 'a;
  hasher : string -> 'a;
  grp : (module EuclideanDomain with type t = 'a); [@opaque]
}
[@@deriving show]

type 'a dsa_keypair = { params : 'a dsa_params; pub : 'a; priv : 'a }

let create_dsa_keypair (type a) ({ p; q; g; grp; hasher } : a dsa_params)
    (randomizer : a -> a) =
  let (module D) = grp in
  let open D in
  let x = randomizer (q - of_int 2) + of_int 1 in
  let module G =
    Make
      (D)
      (struct
        type t = a

        let x = p
      end) in
  let y = groupexp (module G) g (module D) x in
  { params = { p; q; g; hasher; grp }; priv = x; pub = y }

let bigint_sha224_hasher msg =
  Cryptokit.hash_string (Cryptokit.Hash.sha224 ()) msg |> Util.to_hex_num

let bigint_sha1_hasher msg =
  Cryptokit.hash_string (Cryptokit.Hash.sha1 () [@alert "-crypto"]) msg
  |> Util.to_hex_num

(* nonce only exposed for testing, would not be exposed in reality *)
type 'a dsa_signature = { msg : string; signature : 'a * 'a; nonce : 'a }
[@@deriving show]

let dsa_sign (type a) ({ params; pub; priv } : a dsa_keypair) msg
    (randomizer : a -> a) =
  let (module D) = params.grp in
  let open D in
  let { p; q; g; hasher } = params in
  let k =
    let rec choose_k () =
      let r = randomizer (q - of_int 2) in
      if is_negative r || equal r zero then choose_k () else r
    in
    choose_k ()
  in
  let module GP =
    Make
      (D)
      (struct
        type t = a

        let x = p
      end) in
  let module GQ =
    Make
      (D)
      (struct
        type t = a

        let x = q
      end) in
  let r = groupexp (module GP) g (module D) k % q in
  (* assert (not (equal r zero)); *)
  (* Must disable this for challenge 45 *)
  (* must handle reselection for r = 0 / s = 0 cases *)
  let s =
    let open GQ in
    inv k * (hasher msg + (priv * r))
  in
  assert (not (equal s zero));
  { msg; signature = (r, s); nonce = k }

let dsa_verify (type a) ({ params; pub; priv } : a dsa_keypair)
    { msg; signature } =
  let r, s = signature in
  let { p; q; g; hasher; grp } = params in
  let (module D) = grp in
  let open D in
  (* TODO: don't have a bounds mechanism in D yet so can't verify yet.
     actually I suppose we could hack this with is_negative and some subtractions, but meh *)
  let module GQ =
    Make
      (D)
      (struct
        type t = a

        let x = q
      end) in
  let module GP =
    Make
      (D)
      (struct
        type t = a

        let x = p
      end) in
  let w = GQ.inv s in
  let u1 = GQ.( * ) (hasher msg) w in
  let u2 = GQ.( * ) r w in
  let v =
    D.( * )
      (groupexp (module GP) g (module D) u1)
      (groupexp (module GP) pub (module D) u2)
    % p % q
  in
  D.equal v r

let given_dsa_params =
  {
    p =
      Bigint.of_string
        "0x800000000000000089e1855218a0e7dac38136ffafa72eda7859f2171e25e65eac698c1702578b07dc2a1076da241c76c62d374d8389ea5aeffd3226a0530cc565f3bf6b50929139ebeac04f48c3c84afb796d61e5a4f9a8fda812ab59494232c7d2b4deb50aa18ee9e132bfa85ac4374d7f9091abc3d015efc871a584471bb1";
    q = Bigint.of_string "0xf4f47f05794b256174bba6e9b396a7707e563c5b";
    g =
      Bigint.of_string
        "0x5958c9d3898b224b12672c0b98e06c60df923cb8bc999d119458fef538b8fa4046c8db53039db620c094c9fa077ef389b5322a559946a71903f990f1f7e0e025e2d7f7cf494aff1a0470f5b64c36b625a097f1651fe775323556fe00b3608c887892878480e99041be601a62166ca6894bdd41a7054ec89f756ba9fc95302291";
    hasher = bigint_sha224_hasher;
    grp = (module Bigint);
  }

let%test_unit "dsa sign and verifiy" =
  [%test_result: bool] ~expect:true
    (let kp = create_dsa_keypair given_dsa_params Bigint.random in
     let msg =
       "He was baby tuckoo. The moocow came down the road where Betty Byrne \
        lived: she sold lemon platt."
     in
     dsa_verify kp @@ dsa_sign kp msg Bigint.random)
