open Base

let seconds_since_epoch () =
  Core.Time_ns.to_int_ns_since_epoch @@ Core.Time_ns.now ()
  |> (fun t -> t / 1_000_000_000)
  |> Int32.of_int_exn

let run () =
  Stdio.printf "*** CHALLENGE 22: Crack an MT19937 seed ***\n";
  let hidden_seed = Int32.( - ) (seconds_since_epoch ()) (Random.int32 3000l) in
  let single_result =
    Mt19937.random_int32 (Mt19937.initialize_state hidden_seed)
  in
  let result = ref None in
  let start_time = seconds_since_epoch () in
  for i = 0 to 3500 do
    let open Int32.O in
    let seed_guess = start_time - Int32.of_int_exn i in
    if
      equal_int32 single_result
        (Mt19937.random_int32 (Mt19937.initialize_state seed_guess))
    then result := Some seed_guess
  done;
  assert (Option.is_some !result);
  assert (equal_int32 (Option.value_exn !result) hidden_seed);
  Stdio.printf
    "Correctly guessed %ld was hidden seed from %ld, single result of MT19937!\n"
    hidden_seed single_result;
  (* Runtime_events.Timestamp *)
  (* ;; *)
  Stdio.printf "🎉 All assertions complete! 🎉\n"
