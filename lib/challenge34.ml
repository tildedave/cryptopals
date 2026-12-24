open Base
open Crypto
open Dh
open Padding

let g, p =
  ( Bigint.of_int 2,
    Bigint.of_string
      "0xffffffffffffffffc90fdaa22168c234c4c6628b80dc1cd129024e088a67cc74020bbea63b139b22514a08798e3404ddef9519b3cd3a431b302b0a6df25f14374fe1356d6d51c245e485b576625e7ec6f44c42e9a637ed6b0bff5cb6f406b7edee386bfb5a899fa5ae9f24117c4b1fe649286651ece45b3dc2007cb8a163bf0598da48361c55d39a69163fa8fd24cf5f83655d23dca3ad961c62f356208552bb9ed529077096966d670c354e4abc9804f1746c08ca237327fffffffffffffff"
  )

let run () =
  Stdio.printf
    "*** CHALLENGE 34: Implement a MITM key-fixing attack on Diffie-Hellman \
     with parameter injection ***\n";
  let text =
    "No water. Dry rocks and dry throats, Then thunder, a shower of quotes"
  in
  let padded_text = pad_to_blocksize pad_pkcs7 (Bytes.of_string text) 16 in
  let a_keypair, b_keypair = (create_keypair (g, p), create_keypair (g, p)) in
  let a_secret, a_iv =
    ( (hash_bigint
         (shared_secret a_keypair b_keypair.pub)
         Cryptokit.Hash.sha1 [@alert "-crypto"]),
      Bits.random_bytes 16 )
  in
  let b_secret, b_iv =
    ( (hash_bigint
         (shared_secret b_keypair a_keypair.pub)
         Cryptokit.Hash.sha1 [@alert "-crypto"]),
      Bits.random_bytes 16 )
  in
  let a_encrypted =
    Crypto.aes_cbc_encrypt padded_text (String.sub a_secret ~pos:0 ~len:16) a_iv
  in
  let b_decrypted =
    Crypto.aes_cbc_decrypt a_encrypted (String.sub b_secret ~pos:0 ~len:16) a_iv
  in
  assert (
    equal_string (Bytes.to_string b_decrypted) (Bytes.to_string padded_text));
  Stdio.printf "🎉 All assertions complete! 🎉\n"
