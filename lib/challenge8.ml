open Base
open Bits
open Encoding
open Cryptokit
open Util

(*

Challenge 8 - Detect AES in ECB mode

In this file are a bunch of hex-encoded ciphertexts.

One of them has been encrypted with ECB.

Detect it.

Remember that the problem with ECB is that it is stateless and deterministic; the same 16 byte plaintext block will always produce the same 16 byte ciphertext.

*)

let run () =
  Stdio.printf "*** CHALLENGE 8: Detect AES in ECB mode ***\n";
  let lines = List.map ~f:from_hex_string (file_to_lines "8.txt") in
  let winners =
    List.sort
      ~compare:(fun k1 k2 -> -1 * compare (snd k1) (snd k2))
      (List.mapi
         ~f:(fun n b ->
           let reps =
             List.fold ~f:( + ) ~init:0
               (List.map ~f:(num_repetitions b) (Util.range 3 30))
           in
           (n, reps))
         lines)
  in
  let winner, score = List.hd_exn winners in
  let _, runner_up_score = List.nth_exn winners 1 in
  Stdio.printf "%d is the winner with score %d! (runner_up_score: %d)\n" winner
    score runner_up_score;
  assert (equal_int winner 132);
  Stdio.printf "🎉 All assertions complete! 🎉\n"
