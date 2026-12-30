open Cmdliner
open Wordle

(* The interface in a real terminal: draw, wait for a key, repeat until it quits. *)
let run ~metric ~rare rows =
  let term = Notty_unix.Term.create () in
  let rec loop t =
    Notty_unix.Term.image term (View.render t (Notty_unix.Term.size term));
    match Notty_unix.Term.event term with
    | `End -> ()
    | `Key k -> Option.iter loop (View.handle t k)
    | `Resize _ | `Mouse _ | `Paste _ -> loop t
  in
  Fun.protect ~finally:(fun () -> Notty_unix.Term.release term) (fun () -> loop (View.init ~metric ~rare rows))

let print ~metric ~rare ~count rows =
  let open Solver in
  let r = solve ~metric ~rare rows in
  let n = Array.length r.candidates in
  if n <> 1 then Printf.printf "%d possible answers\n" n;
  if n = 0 then print_endline "No word fits. Check the marks."
  else if n = 1 then Printf.printf "The answer is %s.\n" (String.uppercase_ascii words.(r.candidates.(0)))
  else begin
    let line (i, s) =
      let w = words.(i) in
      let notes = (if repeats w then [ "repeats a letter" ] else []) @ if i >= n_answers then [ "rare" ] else [] in
      Printf.printf "  %s  %5.2f bits  %6.1f left%s\n" w s.bits s.left
        (if notes = [] then "" else "  (" ^ String.concat ", " notes ^ ")")
    in
    Array.to_seq r.ranked |> Seq.take count |> Seq.iter line;
    if n > count then Printf.printf "  …and %d more\n" (n - count);
    match r.probe with
    | Some (g, s) ->
        Printf.printf "\nTo narrow it down faster, try %s (%.2f bits, %.1f left). It can't be the answer.\n" words.(g)
          s.bits s.left
    | None -> ()
  end

let main metric rare count interactive rows =
  let rec parse acc = function
    | [] -> Ok (List.rev acc)
    | s :: rest -> ( match Solver.parse_row s with Ok r -> parse (r :: acc) rest | Error e -> Error e)
  in
  match parse [] rows with
  | Error e -> `Error (false, e)
  | Ok rows ->
      if interactive || (rows = [] && Unix.isatty Unix.stdout) then run ~metric ~rare rows
      else print ~metric ~rare ~count rows;
      `Ok ()

let metric =
  Arg.(
    value
    & opt (enum [ ("bits", Solver.Bits); ("left", Solver.Left) ]) Solver.Bits
    & info [ "rank" ] ~docv:"HOW"
        ~doc:
          "Rank suggestions by $(b,bits), the information a guess reveals (how evenly it splits the words), or by \
           $(b,left), the fewest words still possible afterwards on average.")

let rare = Arg.(value & flag & info [ "r"; "rare" ] ~doc:"Allow rare words (the wider list of accepted guesses) as answers.")
let count = Arg.(value & opt int 20 & info [ "n"; "count" ] ~docv:"N" ~doc:"Show at most $(docv) suggestions.")

let interactive =
  Arg.(value & flag & info [ "i"; "interactive" ] ~doc:"Open the full-screen interface, starting with the guesses given.")

let rows =
  Arg.(
    value & pos_all string []
    & info [] ~docv:"GUESS:MARKS"
        ~doc:
          "A guess and the colours it got, such as $(b,raise:xxxyx): $(b,g) green, $(b,y) yellow, anything else grey.")

let cmd =
  let doc = "suggest the next Wordle guess" in
  let man =
    [
      `S Manpage.s_description;
      `P
        "Keeps every word that would have produced exactly the colours each guess got, and ranks them by the \
         information a guess would reveal, in bits, or with $(b,--rank=left) by the fewest words left on average. A \
         word that repeats a letter usually tests fewer letters, so it usually ranks lower.";
      `P "With no guesses on a terminal, opens a full-screen interface; with guesses, prints the suggestions.";
      `S "KEYS";
      `P
        "Type a guess and press Enter. Space changes the tile under the cursor from grey to yellow to green; arrows \
         move; 1-5 change tile N of the current guess. Tab fills in the next suggestion. Delete removes the guess \
         under the cursor. Ctrl-N starts a new game, Ctrl-R toggles rare words, Ctrl-L switches ranking between bits and words left, Esc quits.";
      `S Manpage.s_examples;
      `Pre "  wordle raise:xxxyx mason:xxyyx";
    ]
  in
  Cmd.v (Cmd.info "wordle" ~doc ~man) Term.(ret (const main $ metric $ rare $ count $ interactive $ rows))

let () = exit (Cmd.eval cmd)
