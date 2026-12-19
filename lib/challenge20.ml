open Base
open Bits
open Encoding
open Util

(*

Break fixed-nonce CTR statistically
In this file find a similar set of Base64'd plaintext. Do with them exactly what you did with the first, but solve the problem differently.

Instead of making spot guesses at to known plaintext, treat the collection of ciphertexts the same way you would repeating-key XOR.

Obviously, CTR encryption appears different from repeated-key XOR, but with a fixed nonce they are effectively the same thing.

To exploit this: take your collection of ciphertexts and truncate them to a common length (the length of the smallest ciphertext will work).

Solve the resulting concatenation of ciphertexts as if for repeating- key XOR, with a key size of the length of the ciphertext you XOR'd.

*)

let split_bytes byte_list size =
  let buckets = Hashtbl.create (module Int) ~size in
  List.iter
    ~f:(fun k -> Hashtbl.set buckets ~key:k ~data:Stdlib.Bytes.empty)
    (range 0 size);
  List.iter
    ~f:(fun bytes ->
      Stdlib.Bytes.iteri
        (fun n c ->
          let bucket = Hashtbl.find_exn buckets n in
          (* this is stupid inefficient *)
          Hashtbl.set buckets ~key:n
            ~data:(Stdlib.Bytes.cat bucket (Bytes.make 1 c)))
        bytes)
    byte_list;
  List.fold
    ~f:(fun acc n -> Hashtbl.find_exn buckets n :: acc)
    ~init:[]
    (List.rev (range 0 size))

let break_fixed_nonce_ctr ciphers =
  let keysize =
    List.fold
      ~f:(fun acc bytes ->
        let len = Bytes.length bytes in
        if len < acc then len else acc)
      ~init:Int.max_value ciphers
  in
  let truncated_ciphers =
    List.map ~f:(fun bytes -> Bytes.sub bytes ~pos:0 ~len:keysize) ciphers
  in
  let keystream = Bytes.create keysize in
  let buckets = split_bytes truncated_ciphers keysize in
  List.iteri
    ~f:(fun n v ->
      let i, score, loser_score, candidate =
        Decrypto.brute_force_single_xor v
      in
      Bytes.set keystream n (Stdlib.Char.chr i))
    buckets;
  List.map ~f:(fun bytes -> fixed_xor keystream bytes) truncated_ciphers

let run () =
  Stdio.printf "*** CHALLENGE 20: Break fixed-nonce CTR statistically ***\n";
  let ciphers = List.map ~f:from_base64_string (file_to_lines "20.txt") in
  let decrypted_ciphers = break_fixed_nonce_ctr ciphers in
  List.iteri
    ~f:(fun n line -> Stdio.printf "n=%d line=%s\n" n (Bytes.to_string line))
    (List.take decrypted_ciphers 5);
  assert_strings_equal
    "i'm rated \"R\"...this is a warning, ya better void / Po"
    (Bytes.to_string (List.nth_exn decrypted_ciphers 0));
  assert_strings_equal "this is off limits, so your visions are blurry / All y"
    (Bytes.to_string (List.nth_exn decrypted_ciphers 9));
  (* let's test this method on the strings from challenge 19 too *)
  let decrypted_challenge19_ciphers =
    break_fixed_nonce_ctr Challenge19.encrypted_lines
  in
  List.iteri
    ~f:(fun n line -> Stdio.printf "n=%d line=%s\n" n (Bytes.to_string line))
    (List.take decrypted_challenge19_ciphers 5);
  assert_strings_equal "i have met them at c"
    (Bytes.to_string (List.nth_exn decrypted_challenge19_ciphers 0));
  Stdio.printf "🎉 All assertions complete! 🎉\n";
  ()
