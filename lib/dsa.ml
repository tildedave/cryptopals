open Base
open Numtheory

type 'a dsa_params = { p : 'a; q : 'a; g : 'a }
type 'a dsa_keypair = { params : 'a dsa_params; pub : 'a; priv : 'a }

let create_dsa_keypair (type a) (module D : EuclideanDomain with type t = a)
    { p; q; g } (randomizer : a -> a) =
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
  { params = { p; q; g }; priv = x; pub = y }

let bigint_sha224_hasher msg =
  let h = Cryptokit.Hash.sha224 () in
  h#add_string msg;
  h#result |> Util.to_hex |> (fun s -> "0x" ^ s) |> Bigint.of_string

let dsa_sign (type a) (module D : EuclideanDomain with type t = a) msg
    { params; pub; priv } (randomizer : a -> a) (hasher : string -> a) =
  let open D in
  let { p; q; g } = params in
  let k = randomizer (q - of_int 2) + of_int 1 in
  let module GP =
    Make
      (D)
      (struct
        type t = a

        let x = p
      end) in
  let r = groupexp (module GP) g (module D) k % q in
  (* must handle reselection for r = 0 case *)
  let s = GP.inv k * (hasher msg + (priv * r)) % q in
  (r, s)
