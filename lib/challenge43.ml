open Base
open Dsa
open Numtheory

let recover_private_key (type a) (module D : EuclideanDomain with type t = a)
    { params; pub = _; priv = _ } { msg; signature = r, s; nonce = k } =
  let { p; q; g; hasher } = params in
  let open D in
  invmod_exn (module D) r q * ((s * k) - hasher msg) % q

let%test_unit "recover_private_key" =
  let kp =
    create_dsa_keypair
      (module Bigint)
      given_dsa_params Bigint.random bigint_sha224_hasher
  in
  let msg =
    {|A Phoenician named Phlebas forgot
About birds and his business—the lot,
Which is no surprise,
Since he’d met his demise
And been left in the ocean to rot.|}
  in
  [%test_result: Bigint.t] ~expect:kp.priv
    (recover_private_key
       (module Bigint)
       kp
       (dsa_sign (module Bigint) kp msg Bigint.random))

let%test_unit "sha1 works like I expect" =
  let msg =
    {|For those that envy a MC it can be hazardous to your health
So be friendly, a matter of life and death, just like a etch-a-sketch
|}
  in
  [%test_result: Bigint.t]
    ~expect:(Bigint.of_string "0xd2d0714f014a9784047eaeccf956520045c45265")
    (Util.to_hex_num
       (Cryptokit.hash_string (Cryptokit.Hash.sha1 () [@alert "-crypto"]) msg))

let run () =
  Stdio.printf "*** CHALLENGE 43: DSA key recovery from nonce\n";
  let msg =
    {|For those that envy a MC it can be hazardous to your health
So be friendly, a matter of life and death, just like a etch-a-sketch
|}
  in
  (* let hash_msg =
    Util.to_hex_num
      (Cryptokit.hash_string (Cryptokit.Hash.sha1 () [@alert "-crypto"]) msg)
  in *)
  let given_signature =
    {
      msg;
      signature =
        ( Bigint.of_string "548099063082341131477253921760299949438196259240",
          Bigint.of_string "857042759984254168557880549501802188789837994940" );
      nonce = Bigint.zero;
    }
  in
  let r, s = given_signature.signature in
  let kp =
    {
      params = { given_dsa_params with hasher = bigint_sha1_hasher };
      pub =
        Bigint.of_string
          "0x84ad4719d044495496a3201c8ff484feb45b962e7302e56a392aee4abab3e4bdebf2955b4736012f21a08084056b19bcd7fee56048e004e44984e2f411788efdc837a0d2e5abb7b555039fd243ac01f0fb2ed1dec568280ce678e931868d23eb095fde9d3779191b8c0299d6e07bbb283e6633451e535c45513b2d33c99ea17";
      priv = Bigint.zero;
    }
  in
  let result =
    List.find_map
      ~f:(fun nonce ->
        let x =
          recover_private_key
            (module Bigint)
            kp
            { given_signature with nonce = Bigint.of_int nonce }
        in
        let signed =
          dsa_sign
            (module Bigint)
            { kp with priv = x } msg
            (fun _ -> Bigint.of_int nonce)
        in
        let r', s' = signed.signature in
        if Bigint.equal r r' && Bigint.equal s s' then Some { kp with priv = x }
        else None)
      (List.tl_exn (List.init (1 lsl 16) ~f:Fn.id))
  in
  assert (Option.is_some result);
  let kp = Option.value_exn result in
  let sha1_hash =
    Util.to_hex
      (Cryptokit.hash_string
         (Cryptokit.Hash.sha1 () [@alert "-crypto"])
         (String.drop_prefix (Bigint.Hex.to_string kp.priv) 2))
  in
  assert (equal_string sha1_hash "0954edd5e0afe5542a4adf012611a91912a3ec16");
  Stdio.printf
    "Verified sha1_hash of private key = \
     0954edd5e0afe5542a4adf012611a91912a3ec16\n";
  Stdio.printf "🎉 All assertions complete! 🎉\n"
