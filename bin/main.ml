open Cmdliner

let print ~rare ~count rows =
  let open Solver in
  let r = solve ~rare rows in
  let n = Array.length r.candidates in
  if n <> 1 then Printf.printf "%d possible answers\n" n;
  if n = 0 then print_endline "No word fits. Check the marks."
  else if n = 1 then Printf.printf "The answer is %s.\n" (String.uppercase_ascii words.(r.candidates.(0)))
  else begin
    let line (i, h) =
      let w = words.(i) in
      let notes = (if repeats w then [ "repeats a letter" ] else []) @ if i >= n_answers then [ "rare" ] else [] in
      Printf.printf "  %s  %5.2f bits%s\n" w h (if notes = [] then "" else "  (" ^ String.concat ", " notes ^ ")")
    in
    Array.iteri (fun k x -> if k < count then line x) r.ranked;
    if n > count then Printf.printf "  …and %d more\n" (n - count);
    match r.probe with
    | Some (g, h) ->
        Printf.printf "\nTo narrow it down faster, try %s (%.2f bits). It can't be the answer.\n" words.(g) h
    | None -> ()
  end

let main rare count interactive rows =
  let rec parse acc = function
    | [] -> Ok (List.rev acc)
    | s :: rest -> ( match Solver.parse_row s with Ok r -> parse (r :: acc) rest | Error e -> Error e)
  in
  match parse [] rows with
  | Error e -> `Error (false, e)
  | Ok rows ->
      if interactive || (rows = [] && Unix.isatty Unix.stdout) then Tui.run ~rare rows
      else print ~rare ~count rows;
      `Ok ()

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
         information a guess would reveal, in bits. A word that repeats a letter tests fewer letters, so it ranks lower.";
      `P "With no guesses on a terminal, opens a full-screen interface; with guesses, prints the suggestions.";
      `S "KEYS";
      `P
        "Type a guess and press Enter. Space changes the tile under the cursor from grey to yellow to green; arrows \
         move; 1-5 change tile N of the current guess. Tab fills in the next suggestion. Delete removes the guess \
         under the cursor. Ctrl-N starts a new game, Ctrl-R toggles rare words, Esc quits.";
      `S Manpage.s_examples;
      `Pre "  wordle raise:xxxyx mason:xxyyx";
    ]
  in
  Cmd.v (Cmd.info "wordle" ~doc ~man) Term.(ret (const main $ rare $ count $ interactive $ rows))

let () = exit (Cmd.eval cmd)
