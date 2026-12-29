open Cryptopals
open Base

let challenge_map =
  Map.of_alist_exn
    (module Int)
    [
      (1, Challenge1.run);
      (2, Challenge2.run);
      (3, Challenge3.run);
      (4, Challenge4.run);
      (5, Challenge5.run);
      (6, Challenge6.run);
      (7, Challenge7.run);
      (8, Challenge8.run);
      (9, Challenge9.run);
      (10, Challenge10.run);
      (11, Challenge11.run);
      (12, Challenge12.run);
      (13, Challenge13.run);
      (* (14, Challenge14.run); *)
      (15, Challenge15.run);
      (16, Challenge16.run);
      (17, Challenge17.run);
      (18, Challenge18.run);
      (* (19, Challenge19.run); *)
      (20, Challenge20.run);
      (21, Challenge21.run);
      (22, Challenge22.run);
      (23, Challenge23.run);
      (24, Challenge24.run);
      (33, Challenge33.run);
      (34, Challenge34.run);
      (35, Challenge35.run);
      (39, Challenge39.run);
      (40, Challenge40.run);
      (41, Challenge41.run);
      (42, Challenge42.run);
      (43, Challenge43.run);
      (44, Challenge44.run);
      (45, Challenge45.run);
      (46, Challenge46.run);
    ]

let () =
  Random.self_init ();
  let argv = Sys.get_argv () in
  match if Array.length argv > 1 then argv.(1) else "all" with
  | "all" -> List.iter (Map.data challenge_map) ~f:(fun f -> f ())
  | num -> (
      let open Option.Monad_infix in
      match Int.of_string_opt num >>= Map.find challenge_map with
      | None -> failwith "invalid challenge"
      | Some f -> f ())
