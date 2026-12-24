open Base
open Crypto
open Dh
open Padding

let g, p =
  ( Bigint.of_int 2,
    Bigint.of_string
      "0xffffffffffffffffc90fdaa22168c234c4c6628b80dc1cd129024e088a67cc74020bbea63b139b22514a08798e3404ddef9519b3cd3a431b302b0a6df25f14374fe1356d6d51c245e485b576625e7ec6f44c42e9a637ed6b0bff5cb6f406b7edee386bfb5a899fa5ae9f24117c4b1fe649286651ece45b3dc2007cb8a163bf0598da48361c55d39a69163fa8fd24cf5f83655d23dca3ad961c62f356208552bb9ed529077096966d670c354e4abc9804f1746c08ca237327fffffffffffffff"
  )

type message =
  | Begin
  | SendParams of { p : Bigint.t; g : Bigint.t; pub : Bigint.t }
  | PublicKey of Bigint.t
  | EncryptedMessage of { ciphertext : bytes; iv : bytes }
  | VerifyEncryptedMessage of { ciphertext : bytes; iv : bytes }
  | Success
  | Failure
  | Final
[@@deriving equal, show]

type actor_state = {
  mutable pk : Bigint.t option;
  mutable secret : string option;
}

let create_secret state kp partner_pk =
  state.pk <- Some partner_pk;
  state.secret <-
    Some
      (hash_bigint
         (shared_secret kp partner_pk)
         Cryptokit.Hash.sha1 [@alert "-crypto"])

let secret_key state = String.sub (Option.value_exn state.secret) ~pos:0 ~len:16

let a_actor actor_name text ~g ~p =
  let kp = create_keypair ~g ~p in
  let state = { pk = None; secret = None } in
  let padded_text = pad_to_blocksize pad_pkcs7 (Bytes.of_string text) 16 in
  fun message ->
    match message with
    | Begin -> SendParams { p; g; pub = kp.pub }
    | PublicKey partner_pk -> begin
        create_secret state kp partner_pk;
        let iv = Bits.random_bytes 16 in
        EncryptedMessage
          {
            ciphertext =
              Crypto.aes_cbc_encrypt padded_text (secret_key state) iv;
            iv;
          }
      end
    | VerifyEncryptedMessage { ciphertext; iv } ->
        let decrypted =
          Crypto.aes_cbc_decrypt ciphertext (secret_key state) iv
        in
        if
          equal_string (Bytes.to_string decrypted) (Bytes.to_string padded_text)
        then Success
        else Failure
    | _ ->
        Printf.failwithf "[%s] received invalid message: %s" actor_name
          (show_message message) ()

let b_actor actor_name =
  let state = { pk = None; secret = None } in
  let kp = ref None in
  fun message ->
    match message with
    | SendParams { p; g; pub } -> begin
        let kp_ = create_keypair ~g ~p in
        kp := Some kp_;
        create_secret state kp_ pub;
        PublicKey kp_.pub
      end
    | EncryptedMessage { ciphertext; iv } ->
        let decrypted =
          Crypto.aes_cbc_decrypt ciphertext (secret_key state) iv
        in
        let return_iv = Bits.random_bytes 16 in
        VerifyEncryptedMessage
          {
            (* don't need to re-pad ? *)
            ciphertext =
              Crypto.aes_cbc_encrypt decrypted (secret_key state) return_iv;
            iv = return_iv;
          }
    | Success | Failure -> message
    | _ ->
        Printf.failwithf "[%s] received invalid message: %s" actor_name
          (show_message message) ()

let mitm_actor actor_name confirm_text =
  let zero_key =
    String.sub
      (hash_bigint Bigint.zero Cryptokit.Hash.sha1 [@alert "-crypto"])
      ~pos:0 ~len:16
  in
  fun message ->
    match message with
    | SendParams { p; g; pub = _ } -> SendParams { p; g; pub = p }
    | PublicKey partner_pk -> PublicKey p
    | EncryptedMessage { ciphertext; iv } ->
        let decrypted = Crypto.aes_cbc_decrypt ciphertext zero_key iv in
        assert (
          String.is_substring ~substring:confirm_text
            (Bytes.to_string decrypted));
        EncryptedMessage { ciphertext; iv }
    | _ -> message

(* shared secret would be 0 *)
let%test_unit "shared secret is 0" =
  [%test_result: Bigint.t] ~expect:Bigint.zero
    (let kp = create_keypair ~g ~p in
     Numtheory.groupexp_bigint kp.grp p kp.priv)

let run () =
  Stdio.printf
    "*** CHALLENGE 34: Implement a MITM key-fixing attack on Diffie-Hellman \
     with parameter injection ***\n";
  let text =
    {|In April one seldom feels cheerful;
Dry stones, sun and dust make me fearful;
Clairvoyants distress me,
Commuters depress me—
Met Stetson and gave him an earful.|}
  in
  let a_actor, b_actor = (a_actor "A" text ~g ~p, b_actor "B") in
  let eve_actor = mitm_actor "E" text in
  let normal_sequence =
    Sequence.unfold ~init:Begin ~f:(fun msg ->
        (* Stdio.printf "message to A -> %s\n" (show_message msg); *)
        match msg with
        | Final -> None
        | Success | Failure -> Some (msg, Final)
        | msg -> Some (msg, b_actor (a_actor msg)))
  in
  assert (
    equal_message Success (List.hd_exn (Sequence.to_list_rev normal_sequence)));
  let mitm_sequence =
    Sequence.unfold ~init:Begin ~f:(fun msg ->
        (* Stdio.printf "message to A -> %s\n" (show_message msg); *)
        match msg with
        | Final -> None
        | Success | Failure -> Some (msg, Final)
        | msg -> Some (msg, eve_actor (b_actor (eve_actor (a_actor msg)))))
  in
  assert (
    equal_message Success (List.hd_exn (Sequence.to_list_rev mitm_sequence)));
  Stdio.printf "🎉 All assertions complete! 🎉\n"
