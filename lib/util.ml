open Base

(* Utility functions *)

let mapt2 f (a, b) = (f a, f b)
let mapt3 f (a, b, c) = (f a, f b, f c)
let mapt4 f (a, b, c, d) = (f a, f b, f c, f d)

let rec gcd n m =
  let r = n % m in
  if equal_int r 0 then m else gcd m r

let imod m n =
  let a = m % n in
  if a < 0 then a + n else a

let _ =
  assert (equal_int (gcd 6 2) 2);
  assert (equal_int (gcd 6 4) 2);
  assert (equal_int (gcd 15 13) 1)

let hashtbl_items = Hashtbl.to_alist

let hashtbl_find_with_default h k d =
  match Hashtbl.find h k with None -> d | Some v -> v

let range m n =
  let rec range_helper i j =
    if equal_int i j then [] else i :: range_helper (i + 1) j
  in
  assert (m >= 0);
  assert (n >= 0);
  assert (m < n);
  range_helper m n

(* Not efficient ;) *)
let implode cl = String.concat ~sep:"" (List.map ~f:(String.make 1) cl)

let rec take l n =
  if n = 0 then [] else match l with [] -> [] | x :: xs -> x :: take xs (n - 1)

let replace_all str sub by =
  String.substr_replace_all str ~pattern:sub ~with_:by

let assert_strings_equal str expected = assert (String.equal str expected)
let assert_bytes_equal bytes expected = assert (Bytes.equal bytes expected)

let bytes_to_hex_string bytes =
  let s = ref "" in
  for i = 0 to Bytes.length bytes - 1 do
    s := !s ^ Printf.sprintf "%x" (Char.to_int (Bytes.get bytes i))
  done;
  !s

let file_to_lines filename =
  In_channel.with_open_text filename In_channel.input_lines

let int32_as_word_to_int x = Int32.to_int_trunc x land 0xFFFFFFFF

let to_hex s =
  String.concat_map s ~f:(fun c -> Printf.sprintf "%02x" (Char.to_int c))

let to_hex_num s = s |> to_hex |> fun s -> Bigint.of_string ("0x" ^ s)
