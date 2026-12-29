open Base
open Dsa
open Numtheory

let signatures : (Bigint.t dsa_signature * string) list =
  [
    ( {
        msg = "Listen for me, you better listen for me now. ";
        signature =
          ( Bigint.of_string "1105520928110492191417703162650245113664610474875",
            Bigint.of_string "1267396447369736888040262262183731677867615804316"
          );
        nonce = Bigint.zero;
      },
      "a4db3de27e2db3e5ef085ced2bced91b82e0df19" );
    ( {
        msg = "Listen for me, you better listen for me now. ";
        signature =
          ( Bigint.of_string "51241962016175933742870323080382366896234169532",
            Bigint.of_string "29097472083055673620219739525237952924429516683"
          );
        nonce = Bigint.zero;
      },
      "a4db3de27e2db3e5ef085ced2bced91b82e0df19" );
    ( {
        msg = "When me rockin' the microphone me rock on steady, ";
        signature =
          ( Bigint.of_string "228998983350752111397582948403934722619745721541",
            Bigint.of_string "277954141006005142760672187124679727147013405915"
          );
        nonce = Bigint.zero;
      },
      "21194f72fe39a80c9c20689b8cf6ce9b0e7e52d4" );
    ( {
        msg = "Yes a Daddy me Snow me are de article dan. ";
        signature =
          ( Bigint.of_string "1099349585689717635654222811555852075108857446485",
            Bigint.of_string "1013310051748123261520038320957902085950122277350"
          );
        nonce = Bigint.zero;
      },
      "1d7aaaa05d2dee2f7dabdc6fa70b6ddab9c051c5" );
    ( {
        msg = "But in a in an' a out de dance em ";
        signature =
          ( Bigint.of_string "425320991325990345751346113277224109611205133736",
            Bigint.of_string "203941148183364719753516612269608665183595279549"
          );
        nonce = Bigint.zero;
      },
      "6bc188db6e9e6c7d796f7fdd7fa411776d7a9ff" );
    ( {
        msg = "Aye say where you come from a, ";
        signature =
          ( Bigint.of_string "486260321619055468276539425880393574698069264007",
            Bigint.of_string "502033987625712840101435170279955665681605114553"
          );
        nonce = Bigint.zero;
      },
      "5ff4d4e8be2f8aae8a5bfaabf7408bd7628f43c9" );
    ( {
        msg = "People em say ya come from Jamaica, ";
        signature =
          ( Bigint.of_string "537050122560927032962561247064393639163940220795",
            Bigint.of_string "1133410958677785175751131958546453870649059955513"
          );
        nonce = Bigint.zero;
      },
      "7d9abd18bbecdaa93650ecc4da1b9fcae911412" );
    ( {
        msg = "But me born an' raised in the ghetto that I want yas to know, ";
        signature =
          ( Bigint.of_string "826843595826780327326695197394862356805575316699",
            Bigint.of_string "559339368782867010304266546527989050544914568162"
          );
        nonce = Bigint.zero;
      },
      "88b9e184393408b133efef59fcef85576d69e249" );
    ( {
        msg = "Pure black people mon is all I mon know. ";
        signature =
          ( Bigint.of_string "1105520928110492191417703162650245113664610474875",
            Bigint.of_string "1021643638653719618255840562522049391608552714967"
          );
        nonce = Bigint.zero;
      },
      "d22804c4899b522b23eda34d2137cd8cc22b9ce8" );
    ( {
        msg = "Yeah me shoes a an tear up an' now me toes is a show a ";
        signature =
          ( Bigint.of_string "51241962016175933742870323080382366896234169532",
            Bigint.of_string "506591325247687166499867321330657300306462367256"
          );
        nonce = Bigint.zero;
      },
      "bc7ec371d951977cba10381da08fe934dea80314" );
    ( {
        msg = "Where me a born in are de one Toronto, so ";
        signature =
          ( Bigint.of_string "228998983350752111397582948403934722619745721541",
            Bigint.of_string "458429062067186207052865988429747640462282138703"
          );
        nonce = Bigint.zero;
      },
      "d6340bfcda59b6b75b59ca634813d572de800e8f" );
  ]

let run () =
  Stdio.printf "*** CHALLENGE 44: DSA nonce recovery from repeated nonce\n";
  (* repeated nonce = r is repeated *)
  let result =
    let open Option.Monad_infix in
    List.find
      ~f:(fun ((sig1, _), (sig2, _)) ->
        (not (equal_string sig1.msg sig2.msg))
        && Bigint.equal (fst sig1.signature) (fst sig2.signature))
      (List.cartesian_product signatures signatures)
    >>| fun ((sig1, m1), (sig2, m2)) ->
    let open Bigint.O in
    let s_inv =
      invmod_exn
        (module Bigint)
        (snd sig1.signature - snd sig2.signature)
        given_dsa_params.q
    in
    let k =
      (bigint_sha1_hasher sig1.msg - bigint_sha1_hasher sig2.msg)
      * s_inv % given_dsa_params.q
    in
    let kp =
      {
        params = { given_dsa_params with hasher = bigint_sha1_hasher };
        pub =
          Bigint.of_string
            "0x2d026f4bf30195ede3a088da85e398ef869611d0f68f0713d51c9c1a3a26c95105d915e2d8cdf26d056b86b8a7b85519b1c23cc3ecdc6062650462e3063bd179c2a6581519f674a61f1d89a1fff27171ebc1b93d4dc57bceb7ae2430f98a6a4d83d8279ee65d71c1203d2c96d65ebbf7cce9d32971c3de5084cce04a2e147821";
        priv = Bigint.zero;
      }
    in
    let priv =
      Challenge43.recover_private_key (module Bigint) kp { sig1 with nonce = k }
    in
    let kp = { kp with priv } in
    let r1, s1 =
      (dsa_sign (module Bigint) kp sig1.msg (fun _ -> k)).signature
    in
    let r2, s2 =
      (dsa_sign (module Bigint) kp sig2.msg (fun _ -> k)).signature
    in
    assert (Bigint.equal r1 (fst sig1.signature));
    assert (Bigint.equal s1 (snd sig1.signature));
    assert (Bigint.equal r2 (fst sig2.signature));
    assert (Bigint.equal s2 (snd sig2.signature));
    Stdio.printf
      "re-verified DSA signatures with private key and recovered nonce\n";
    kp
  in
  assert (Option.is_some result);
  let kp = Option.value_exn result in
  let sha1_hash =
    Cryptokit.hash_string
      (Cryptokit.Hash.sha1 () [@alert "-crypto"])
      (String.drop_prefix (Bigint.Hex.to_string kp.priv) 2)
  in
  assert (
    equal_string (Util.to_hex sha1_hash)
      "ca8f6f7c66fa362d40760d135b763eb8527d3d52");
  Stdio.printf "verified private key hash = %s \\o/\n" (Util.to_hex sha1_hash);
  Stdio.printf "🎉 All assertions complete! 🎉\n"
