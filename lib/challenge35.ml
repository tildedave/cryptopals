open Base
open Dh
open Challenge34

let mitm_actor_g_one actor_name confirm_text =
  let one_key =
    String.sub
      (hash_bigint Bigint.one Cryptokit.Hash.sha1 [@alert "-crypto"])
      ~pos:0 ~len:16
  in
  fun message ->
    match message with
    | SendParams { p; g; pub } -> SendParams { p; g = Bigint.one; pub }
    | EncryptedMessage { ciphertext; iv } ->
        let decrypted = Crypto.aes_cbc_decrypt ciphertext one_key iv in
        assert (
          String.is_substring ~substring:confirm_text
            (Bytes.to_string decrypted));
        Success
        (* B is using secret key (A ** b) % p which we don't have access to
           unless we do some shenanigans on A's public key *)
    | _ -> message

let mitm_actor_g_p actor_name confirm_text =
  let zero_key =
    String.sub
      (hash_bigint Bigint.zero Cryptokit.Hash.sha1 [@alert "-crypto"])
      ~pos:0 ~len:16
  in
  fun message ->
    match message with
    | SendParams { p; g; pub } -> SendParams { p; g = p; pub }
    | EncryptedMessage { ciphertext; iv } ->
        let decrypted = Crypto.aes_cbc_decrypt ciphertext zero_key iv in
        assert (
          String.is_substring ~substring:confirm_text
            (Bytes.to_string decrypted));
        Success
        (* B is using secret key (A ** b) % p which we don't have access to
           unless we do some shenanigans on A's public key *)
    | _ -> message

let mitm_actor_g_p_minus_one actor_name confirm_text =
  let one_key =
    String.sub
      (hash_bigint Bigint.one Cryptokit.Hash.sha1 [@alert "-crypto"])
      ~pos:0 ~len:16
  in
  let p_minus_one = ref Bigint.zero in
  let p_minus_one_key () =
    Stdio.printf "%s\n" (Bigint.to_string !p_minus_one);
    String.sub
      (hash_bigint !p_minus_one Cryptokit.Hash.sha1 [@alert "-crypto"])
      ~pos:0 ~len:16
  in
  fun message ->
    match message with
    | SendParams { p; g; pub } ->
        (p_minus_one :=
           let open Bigint.O in
           p - Bigint.one);
        SendParams { p; g = !p_minus_one; pub }
    | EncryptedMessage { ciphertext; iv } ->
        let decrypted_one = Crypto.aes_cbc_decrypt ciphertext one_key iv in
        let decrypted_two =
          Crypto.aes_cbc_decrypt ciphertext (p_minus_one_key ()) iv
        in
        assert (
          String.is_substring ~substring:confirm_text
            (Bytes.to_string decrypted_one)
          || String.is_substring ~substring:confirm_text
               (Bytes.to_string decrypted_two));
        Success
        (* B is using secret key (A ** b) % p which we don't have access to
           unless we do some shenanigans on A's public key *)
    | _ -> message

let run () =
  Stdio.printf
    "*** CHALLENGE 35: Implement DH with negotiated groups, and break with \
     malicious \"g\" parameters ***\n";
  let text =
    {|A Phoenician named Phlebas forgot
About birds and his business–the lot,
Which is no surprise,
Since he’d met his demise
And been left in the ocean to rot.|}
  in
  let a_actor, b_actor = (a_actor "A" text ~g ~p, b_actor "B") in
  assert (
    equal_message Success
      (terminal_state
         (mitm_sequence ~a:a_actor ~b:b_actor ~e:(mitm_actor_g_one "E" text))));
  assert (
    equal_message Success
      (terminal_state
         (mitm_sequence ~a:a_actor ~b:b_actor ~e:(mitm_actor_g_p "E" text))));
  assert (
    equal_message Success
      (terminal_state
         (mitm_sequence ~a:a_actor ~b:b_actor
            ~e:(mitm_actor_g_p_minus_one "E" text))));
  Stdio.printf "🎉 All assertions complete! 🎉\n"
(* g --> used to manipulate public key.  this time we just break the message from B *)
(* B = (g ** b) % p --> B = 1, s = (A ** b) % p *)
(* A = (g ** B) % p <-- note A is using the original g   s = (B ** a) % p *)
(* g = 1 --> B = 1 --> s = 1 *)
(* g = p --> B = 0 --> s = 0 *)
(* g = p - 1 --> B = -1 or B = 1 --> s = p - 1 or s = 1 *)
(* can run three different MITM actors *)
