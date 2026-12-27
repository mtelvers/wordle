(* Full-screen interface: the board on the left, ranked suggestions on the right. *)

open Notty
open Notty.Infix
open Solver

type t = {
  mutable rows : row list;  (** guesses in the order made *)
  mutable input : string;  (** the guess being typed *)
  mutable cur_row : int;  (** = List.length rows when on the input row *)
  mutable cur_col : int;
  mutable rare : bool;
  mutable tab : int;  (** next suggestion Tab will fill in *)
  mutable msg : string;
  mutable result : result;
  mutable quit : bool;
}

let recompute t =
  t.result <- solve ~rare:t.rare t.rows;
  t.tab <- 0

let suggestions t =
  (match t.result.probe with Some (g, _) -> [ g ] | None -> [])
  @ List.map fst (Array.to_list (Array.sub t.result.ranked 0 (min 20 (Array.length t.result.ranked))))

(* ---- drawing ---- *)

let white = A.(fg white ++ st bold)
let dim = A.fg A.(gray 12)
let bold = A.st A.bold
let bg_of = function Grey -> A.bg A.(gray 7) | Yellow -> A.bg A.(rgb ~r:4 ~g:3 ~b:0) | Green -> A.bg A.(rgb ~r:1 ~g:3 ~b:1)
let fg_of = function Grey -> A.fg A.(gray 14) | Yellow -> A.fg A.(rgb ~r:5 ~g:4 ~b:0) | Green -> A.fg A.(rgb ~r:1 ~g:4 ~b:1)

(* A 5x3 tile; [frame] draws a box inside it in that attribute. *)
let tile ?frame ~bg ch =
  let c = I.string (A.( ++ ) bg white) (String.make 1 (Char.uppercase_ascii ch)) in
  let s a x = I.string (A.( ++ ) bg a) x in
  match frame with
  | None -> I.vcat [ s A.empty "     "; s A.empty "  " <|> c <|> s A.empty "  "; s A.empty "     " ]
  | Some f -> I.vcat [ s f "┌───┐"; s f "│ " <|> c <|> s f " │"; s f "└───┘" ]

(* Split [s] on spaces into lines no wider than [w]. *)
let wrap w s =
  let words = String.split_on_char ' ' s in
  let finish cur acc = if cur = "" then acc else cur :: acc in
  let cur, acc =
    List.fold_left
      (fun (cur, acc) wd ->
        if cur = "" then (wd, acc)
        else if String.length cur + 1 + String.length wd <= w then (cur ^ " " ^ wd, acc)
        else (wd, cur :: acc))
      ("", []) words
  in
  List.rev (finish cur acc)

let gap = I.void 1 3

let board t =
  let n = List.length t.rows in
  let done_rows =
    List.mapi
      (fun ri r ->
        List.init 5 (fun j ->
            let bg = bg_of r.marks.(j) in
            let frame = if ri = t.cur_row && j = t.cur_col then Some A.(fg white ++ st bold) else None in
            tile ?frame ~bg r.guess.[j])
        |> List.concat_map (fun i -> [ i; gap ])
        |> I.hcat)
      t.rows
  in
  let input_row =
    List.init 5 (fun j ->
        let ch = if j < String.length t.input then t.input.[j] else ' ' in
        let here = t.cur_row = n && j = min 4 (String.length t.input) in
        tile ~frame:(if here then A.(fg white ++ st bold) else dim) ~bg:A.empty ch)
    |> List.concat_map (fun i -> [ i; gap ])
    |> I.hcat
  in
  I.vcat (List.concat_map (fun r -> [ r; I.void 0 1 ]) (done_rows @ [ input_row ]))

let bar width frac attr =
  let full = int_of_float (Float.round (frac *. float_of_int width)) in
  I.string attr (String.concat "" (List.init full (fun _ -> "█")))
  <|> I.string dim (String.concat "" (List.init (width - full) (fun _ -> "░")))

let panel t h =
  let r = t.result in
  let n = Array.length r.candidates in
  let max_h =
    Float.max (if n > 0 then snd r.ranked.(0) else 0.) (match r.probe with Some (_, h) -> h | None -> 0.)
  in
  let max_h = if max_h = 0. then 1. else max_h in
  let line (i, h) =
    let w = words.(i) in
    let rep = repeats w in
    I.string (if rep then dim else bold) (String.uppercase_ascii w)
    <|> I.string A.empty "  "
    <|> bar 20 (h /. max_h) (fg_of (if rep then Yellow else Green))
    <|> I.string dim (Printf.sprintf " %5.2f bits" h)
    <|> I.string dim (if i >= n_answers then "  rare" else "")
  in
  let head =
    I.string A.(st bold) (Printf.sprintf "%d possible answer%s" n (if n = 1 then "" else "s"))
  in
  if n = 1 then
    I.vcat
      [
        I.string bold "The answer is";
        I.void 0 1;
        I.string A.(fg_of Green ++ st bold) (String.uppercase_ascii words.(r.candidates.(0)));
      ]
  else if n = 0 then I.vcat [ head; I.void 0 1; I.string A.(fg lightred) "No word fits. Check the tile colours." ]
  else
    let probe =
      match r.probe with
      | None -> []
      | Some p ->
          [
            I.void 0 1;
            I.string bold "To narrow it down faster (can't be the answer):";
            line p;
          ]
    in
    let title = "Best guesses that could be the answer" in
    let room = max 1 (h - 4 - List.length probe) in
    let shown = min room (min 20 n) in
    let more = if n > shown then [ I.string dim (Printf.sprintf "…and %d more" (n - shown)) ] else [] in
    I.vcat
      ([ head ] @ probe @ [ I.void 0 1; I.string bold title ]
      @ List.map line (Array.to_list (Array.sub r.ranked 0 shown))
      @ more)

let keys =
  "type a guess, Enter adds it · Space colours the tile under the cursor · ←→↑↓ move · 1-5 colour tile N · Tab fills in a suggestion · Del removes a guess · ^N new game · ^R rare words · Esc quits"

let render t (w, h) =
  let title = I.string A.(st bold) " Wordle solver" <|> I.string dim (if t.rare then "  (including rare words)" else "") in
  let b = I.pad ~l:1 (board t) in
  let foot =
    I.vcat
      [
        I.string A.(fg lightyellow) (" " ^ t.msg);
        I.pad ~l:1 (I.vcat (List.map (I.string dim) (wrap (w - 2) keys)));
      ]
  in
  let body_h = h - 2 - I.height foot in
  let body =
    if w >= 78 then b <|> I.pad ~l:3 (panel t body_h)
    else b <-> panel t (body_h - I.height b)
  in
  I.vcat [ title; I.void 0 1; I.vsnap ~align:`Top (max 0 body_h) body; foot ]

(* ---- keys ---- *)

let cycle t ri j =
  match List.nth_opt t.rows ri with
  | None -> ()
  | Some r ->
      r.marks.(j) <- next r.marks.(j);
      t.cur_row <- ri;
      t.cur_col <- j;
      t.msg <- "";
      recompute t

let handle t key =
  let n = List.length t.rows in
  match key with
  | `Escape, _ | `ASCII 'C', [ `Ctrl ] -> t.quit <- true
  | `ASCII 'N', [ `Ctrl ] ->
      t.rows <- [];
      t.input <- "";
      t.cur_row <- 0;
      t.cur_col <- 0;
      t.msg <- "New game.";
      recompute t
  | `ASCII 'R', [ `Ctrl ] ->
      t.rare <- not t.rare;
      t.msg <- (if t.rare then "Rare words can be answers." else "Only the usual answer list.");
      recompute t
  | `ASCII c, [] when Char.lowercase_ascii c >= 'a' && Char.lowercase_ascii c <= 'z' ->
      if String.length t.input < 5 then begin
        t.input <- t.input ^ String.make 1 (Char.lowercase_ascii c);
        t.msg <- ""
      end
      else t.msg <- "Press Enter to add the guess.";
      t.cur_row <- n;
      t.cur_col <- min 4 (String.length t.input)
  | `ASCII c, [] when c >= '1' && c <= '5' ->
      let ri = if t.cur_row < n then t.cur_row else n - 1 in
      cycle t ri (Char.code c - Char.code '1')
  | `ASCII ' ', [] -> if t.cur_row < n then cycle t t.cur_row t.cur_col
  | `Backspace, _ ->
      if t.input <> "" then t.input <- String.sub t.input 0 (String.length t.input - 1);
      t.cur_row <- n;
      t.cur_col <- String.length t.input
  | `Enter, _ ->
      if String.length t.input < 5 then t.msg <- "A guess needs five letters."
      else if find t.input = None then t.msg <- String.uppercase_ascii t.input ^ " isn't in the word list."
      else begin
        t.rows <- t.rows @ [ { guess = t.input; marks = Array.make 5 Grey } ];
        t.input <- "";
        t.cur_row <- n;
        t.cur_col <- 0;
        t.msg <- "Now colour it to match the game: Space changes the tile, ←/→ move.";
        recompute t
      end
  | `Tab, _ -> (
      match suggestions t with
      | [] -> ()
      | l ->
          t.input <- words.(List.nth l (t.tab mod List.length l));
          t.tab <- t.tab + 1;
          t.cur_row <- n;
          t.cur_col <- 4;
          t.msg <- "Tab again for the next suggestion, Enter to add it.")
  | `Arrow `Left, _ -> t.cur_col <- max 0 (t.cur_col - 1)
  | `Arrow `Right, _ -> t.cur_col <- min 4 (t.cur_col + 1)
  | `Arrow `Up, _ -> t.cur_row <- max 0 (t.cur_row - 1)
  | `Arrow `Down, _ -> t.cur_row <- min n (t.cur_row + 1)
  | `Delete, _ ->
      if t.cur_row < n then begin
        t.rows <- List.filteri (fun i _ -> i <> t.cur_row) t.rows;
        t.cur_row <- min t.cur_row (List.length t.rows);
        t.msg <- "Guess removed.";
        recompute t
      end
  | _ -> ()

let run ~rare rows =
  let t =
    {
      rows;
      input = "";
      cur_row = List.length rows;
      cur_col = 0;
      rare;
      tab = 0;
      msg = "";
      result = solve ~rare rows;
      quit = false;
    }
  in
  let term = Notty_unix.Term.create () in
  let rec loop () =
    Notty_unix.Term.image term (render t (Notty_unix.Term.size term));
    match Notty_unix.Term.event term with
    | `End -> ()
    | `Key k ->
        handle t k;
        if not t.quit then loop ()
    | `Resize _ | `Mouse _ | `Paste _ -> loop ()
  in
  Fun.protect ~finally:(fun () -> Notty_unix.Term.release term) loop
