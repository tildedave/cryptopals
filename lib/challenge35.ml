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
    | SendParams { p; g; pub } ->
        SendParams { p; g = Bigint.one; pub = Bigint.one }
    | EncryptedMessage { ciphertext; iv } ->
        let decrypted = Crypto.aes_cbc_decrypt ciphertext one_key iv in
        assert (
          String.is_substring ~substring:confirm_text
            (Bytes.to_string decrypted));
        (* B is using secret key (A ** b) % p which we don't have access to unless we fool *)
        EncryptedMessage { ciphertext; iv }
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
  let g_one_actor = mitm_actor_g_one "E" text in
  assert (
    equal_message Success
      (terminal_state (mitm_sequence ~a:a_actor ~b:b_actor ~e:g_one_actor)));
  Stdio.printf "🎉 All assertions complete! 🎉\n"
(* g --> used to manipulate public key.  this time we just break the message from B *)
(* B = (g ** b) % p --> B = 1, s = (A ** b) % p *)
(* A = (g ** B) % p <-- note A is using the original g   s = (B ** a) % p *)
(* g = 1 --> B = 1 --> s = 1 *)
(* g = p --> B = 0 --> s = 0 *)
(* g = p - 1 --> B = -1 or B = 1 --> s = p - 1 or s = 1 *)
(* can run three different MITM actors *)
