open Base
open Bits
open Encoding
open Cryptokit
open Util

(*

Challenge 4 - Detect single-character XOR
One of the 60-character strings in this file has been encrypted by single-character XOR.

Find it.

(Your code from #3 should help.)

*)

let run () =
  Stdio.printf "*** CHALLENGE 4: Detect single-character XOR ***\n";
  let lines = file_to_lines "4.txt" in
  let i, s, candidate =
    List.fold
      ~f:(fun best_so_far line ->
        let i, s, _, candidate =
          Decrypto.brute_force_single_xor (from_hex_string line)
        in
        let _, best_score, _ = best_so_far in
        if s > best_score then (i, s, candidate) else best_so_far)
      ~init:(0, -1000, Bytes.create 0)
      lines
  in
  Stdio.printf "Best candidate was %d (score: %d): %s\n" i s
    (Bytes.to_string candidate);
  assert (
    String.equal (Bytes.to_string candidate) "Now that the party is jumping\n");
  Stdio.printf "🎉 All assertions complete! 🎉\n"
