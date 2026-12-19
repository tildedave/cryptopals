open Util
open Base

(* pack 2 4 bit integers into 1 char *)
let pack4 m n =
  assert (equal_int (m land 0x0F) m);
  assert (equal_int (n land 0x0F) n);
  Char.of_int ((m lsl 4) lxor n) |> Option.value_exn

(* pack 4 6 bit integers into 3 chars *)
let pack6 m n o p =
  assert (equal_int (m land 0x3F) m);
  assert (equal_int (n land 0x3F) n);
  assert (equal_int (o land 0x3F) o);
  assert (equal_int (p land 0x3F) p);
  mapt3
    (fun c -> Option.value_exn @@ Char.of_int c)
    ( (m lsl 2) lxor (n lsr 4),
      ((n land 0xF) lsl 4) lxor (o lsr 2),
      ((o land 0x3) lsl 6) lxor p )

let unpack4 c =
  let b = Char.to_int c in
  ((b land 0xF0) lsr 4, b land 0x0F)

let unpack6 m n o =
  let b1, b2, b3 = mapt3 Char.to_int (m, n, o) in
  ( (* 6 MSB of b1 *)
    b1 lsr 2,
    (* 2 LSB of b1, 4 MSB of b2 *)
    ((b1 land 0x3) lsl 4) lxor (b2 lsr 4),
    (* 4 LSB of b1, 2 MSB of b2 *)
    ((b2 land 0xF) lsl 2) lxor (b3 lsr 6),
    (* 6 LSB of b3 *)
    b3 land 0x3F )

let char_apply f c1 c2 =
  Char.of_int (f (Char.to_int c1) (Char.to_int c2)) |> Option.value_exn

let lxor_char c1 c2 = char_apply ( lxor ) c1 c2

let bytes_apply f bytes1 bytes2 =
  assert (equal_int (Bytes.length bytes1) (Bytes.length bytes2));
  Stdlib.Bytes.mapi (fun n b -> f b (Bytes.get bytes2 n)) bytes1

let bytes_xor bytes i c = Bytes.set bytes i (lxor_char (Bytes.get bytes i) c)
let fixed_xor bytes1 bytes2 = bytes_apply lxor_char bytes1 bytes2

let repeating_key_xor bytes key =
  let k_length = String.length key in
  Stdlib.Bytes.mapi (fun n b -> lxor_char b key.[n % k_length]) bytes

let num_set_bits n =
  let rec num_set_bits_helper m i =
    if equal_int m 0 then i
    else num_set_bits_helper (m lsr 1) (i + if equal_int (m % 2) 1 then 1 else 0)
  in
  num_set_bits_helper n 0

let hamming_distance bytes1 bytes2 =
  assert (equal_int (Bytes.length bytes1) (Bytes.length bytes2));
  let d = ref 0 in
  Stdlib.Bytes.iteri
    (fun n c1 ->
      let b1, b2 = mapt2 Char.to_int (c1, Bytes.get bytes2 n) in
      let dist = b1 lxor b2 in
      d := !d + num_set_bits dist)
    bytes1;
  !d

let random_bytes keysize =
  Sequence.unfold ~init:() ~f:(fun _ -> Some (Random.char (), ()))
  |> (fun s -> Sequence.take s keysize)
  |> String.of_sequence |> Bytes.of_string

let num_repetitions bytes block_size =
  let hash_blocks = Hashtbl.create (module String) ~size:20 in
  let repeated = ref 0 in
  for i = 0 to Bytes.length bytes - 1 - block_size do
    let s = Bytes.sub bytes ~pos:i ~len:block_size in
    let v =
      Option.value (Hashtbl.find hash_blocks (Bytes.to_string s)) ~default:0
    in
    Hashtbl.set hash_blocks ~key:(Bytes.to_string s) ~data:(v + 1);
    if v > 0 then repeated := !repeated + 1 else ()
  done;
  !repeated

let nth_block bytes i blocksize =
  Bytes.sub bytes ~pos:(i * blocksize) ~len:blocksize

let first_block bytes = nth_block bytes 0

let last_block bytes blocksize =
  nth_block bytes ((Bytes.length bytes - 1) / blocksize) blocksize

let replace_block bytes block i blocksize =
  let bytes_copy = Bytes.copy bytes in
  Bytes.blit ~src:block ~src_pos:0 ~dst:bytes_copy ~dst_pos:(i * blocksize)
    ~len:blocksize;
  bytes_copy

let num_blocks bytes blocksize = Bytes.length bytes / blocksize

let reverse_bytes bytes =
  (* this is really dumb *)
  let len = Bytes.length bytes in
  let rev_bytes = Bytes.create len in
  for i = 0 to len - 1 do
    Bytes.set rev_bytes i (Bytes.get bytes (len - i - 1))
  done;
  rev_bytes

let repeat_block block i =
  let blocksize = Bytes.length block in
  let bytes = Bytes.create (blocksize * i) in
  for j = 0 to i - 1 do
    Bytes.blit ~src:block ~src_pos:0 ~dst:bytes ~dst_pos:(j * blocksize)
      ~len:blocksize
  done;
  bytes

let _ =
  assert (equal_int (num_set_bits 3) 2);
  assert (equal_int (num_set_bits 7) 3);
  assert (equal_int (num_set_bits 8) 1);
  assert (equal_int (num_set_bits 0) 0);
  assert (equal_int (num_set_bits 15) 4);
  let s1, s2 =
    (Bytes.of_string "this is a test", Bytes.of_string "wokka wokka!!!")
  in
  assert (equal_int (hamming_distance s1 s2) 37)
