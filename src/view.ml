(* The full-screen interface, independent of the terminal: [init], [handle] a key, [render].
   The board is on the left, ranked suggestions on the right. *)

open Notty
open Notty.Infix
open Solver

type t = {
  rows : row list;  (** guesses in the order made *)
  input : string;  (** the guess being typed *)
  cur_row : int;  (** = List.length rows when on the input row *)
  cur_col : int;
  rare : bool;
  metric : metric;
  tab : int;  (** next suggestion Tab will fill in *)
  msg : string;
  result : result;
}

(* Re-solve after the guesses or settings change. *)
let solved t = { t with result = solve ~metric:t.metric ~rare:t.rare t.rows; tab = 0 }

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

let panel t w h =
  let r = t.result in
  let n = Array.length r.candidates in
  (* the bar is full for the best score shown, the probe included *)
  let all = Array.to_list r.ranked @ Option.to_list r.probe |> List.map snd in
  let max_bits = List.fold_left (fun m s -> Float.max m s.bits) 0. all in
  let min_left = List.fold_left (fun m s -> Float.min m s.left) Float.infinity all in
  let frac s =
    match t.metric with
    | Bits -> if max_bits = 0. then 0. else s.bits /. max_bits
    | Left -> if s.left = 0. then 1. else min_left /. s.left
  in
  (* word, bits and words left take 29 columns, "  rare" 6 more, and the last column stays clear *)
  let bar_w = max 6 (min 20 (w - 36)) in
  let num on x = I.string (if t.metric = on then A.empty else dim) x in
  let line (i, s) =
    let w = words.(i) in
    let rep = repeats w in
    I.string (if rep then dim else bold) (String.uppercase_ascii w)
    <|> I.string A.empty "  "
    <|> bar bar_w (frac s) (fg_of (if rep then Yellow else Green))
    <|> num Bits (Printf.sprintf " %5.2f bits" s.bits)
    <|> num Left (Printf.sprintf " %6.1f left" s.left)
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
            I.string bold "Faster, but can't be the answer:";
            line p;
          ]
    in
    let title =
      match t.metric with
      | Bits -> "Could be the answer, by bits"
      | Left -> "Could be the answer, by words left"
    in
    let room = max 1 (h - 4 - List.length probe) in
    let shown = min room n in
    let more = if n > shown then [ I.string dim (Printf.sprintf "…and %d more" (n - shown)) ] else [] in
    I.vcat
      ([ head ] @ probe @ [ I.void 0 1; I.string bold title ]
      @ List.map line (Array.to_list (Array.sub r.ranked 0 shown))
      @ more)

let keys_common =
  "type a guess, Enter adds it \u{b7} Space colours the tile under the cursor \u{b7} \u{2190}\u{2192}\u{2191}\u{2193} move \u{b7} 1-5 colour tile N \u{b7} Tab fills in a suggestion \u{b7} Del removes a guess"

(* Help lines for a terminal, and for a browser, which keeps Ctrl-N and Esc for itself. *)
let keys_terminal = keys_common ^ " \u{b7} ^N new game \u{b7} ^R rare words \u{b7} ^L rank by bits or words left \u{b7} Esc quits"
let keys_browser = keys_common ^ " \u{b7} Alt-N new game \u{b7} Alt-R rare words \u{b7} Alt-L rank by bits or words left"

let render ?(keys = keys_terminal) t (w, h) =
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
    if w >= 78 then b <|> I.pad ~l:3 (panel t (w - I.width b - 3) body_h)
    else b <-> I.pad ~l:1 (panel t (w - 1) (body_h - I.height b))
  in
  I.vcat [ title; I.void 0 1; I.vsnap ~align:`Top (max 0 body_h) body; foot ]

(* ---- keys ---- *)

(* Tile [j] of guess [ri] goes to its next colour. *)
let cycle t ri j =
  if ri < 0 || ri >= List.length t.rows then t
  else
    let bump r = { r with marks = Array.mapi (fun k m -> if k = j then next m else m) r.marks } in
    solved { t with rows = List.mapi (fun i r -> if i = ri then bump r else r) t.rows; cur_row = ri; cur_col = j; msg = "" }

let is_letter c = match Char.lowercase_ascii c with 'a' .. 'z' -> true | _ -> false

let type_letter t c =
  let n = List.length t.rows in
  if String.length t.input >= 5 then { t with msg = "Press Enter to add the guess."; cur_row = n; cur_col = 4 }
  else
    let input = t.input ^ String.make 1 (Char.lowercase_ascii c) in
    { t with input; msg = ""; cur_row = n; cur_col = min 4 (String.length input) }

let add_guess t =
  let n = List.length t.rows in
  if String.length t.input < 5 then { t with msg = "A guess needs five letters." }
  else if find t.input = None then { t with msg = String.uppercase_ascii t.input ^ " isn't in the word list." }
  else
    solved
      {
        t with
        rows = t.rows @ [ { guess = t.input; marks = Array.make 5 Grey } ];
        input = "";
        cur_row = n;
        cur_col = 0;
        msg = "Now colour it to match the game: Space changes the tile, \u{2190}/\u{2192} move.";
      }

let next_suggestion t =
  match suggestions t with
  | [] -> t
  | l ->
      {
        t with
        input = words.(List.nth l (t.tab mod List.length l));
        tab = t.tab + 1;
        cur_row = List.length t.rows;
        cur_col = 4;
        msg = "Tab again for the next suggestion, Enter to add it.";
      }

let remove_guess t =
  if t.cur_row >= List.length t.rows then t
  else
    let rows = List.filteri (fun i _ -> i <> t.cur_row) t.rows in
    solved { t with rows; cur_row = min t.cur_row (List.length rows); msg = "Guess removed." }

let switch_metric t =
  let metric, msg =
    match t.metric with
    | Bits -> (Left, "Ranking by fewest words left on average.")
    | Left -> (Bits, "Ranking by bits: how evenly a guess splits the words.")
  in
  solved { t with metric; msg }

let switch_rare t =
  let rare = not t.rare in
  solved { t with rare; msg = (if rare then "Rare words can be answers." else "Only the usual answer list.") }

(* The state after [key], or [None] to quit. *)
let handle t key =
  let n = List.length t.rows in
  match key with
  | `Escape, _ | `ASCII 'C', [ `Ctrl ] -> None
  | `ASCII ('N' | 'n'), [ (`Ctrl | `Meta) ] -> Some (solved { t with rows = []; input = ""; cur_row = 0; cur_col = 0; msg = "New game." })
  | `ASCII ('L' | 'l'), [ (`Ctrl | `Meta) ] -> Some (switch_metric t)
  | `ASCII ('R' | 'r'), [ (`Ctrl | `Meta) ] -> Some (switch_rare t)
  | `ASCII c, [] when is_letter c -> Some (type_letter t c)
  | `ASCII ('1' .. '5' as c), [] -> Some (cycle t (if t.cur_row < n then t.cur_row else n - 1) (Char.code c - Char.code '1'))
  | `ASCII ' ', [] -> Some (cycle t t.cur_row t.cur_col)
  | `Backspace, _ ->
      let input = if t.input = "" then "" else String.sub t.input 0 (String.length t.input - 1) in
      Some { t with input; cur_row = n; cur_col = String.length input }
  | `Enter, _ -> Some (add_guess t)
  | `Tab, _ -> Some (next_suggestion t)
  | `Arrow `Left, _ -> Some { t with cur_col = max 0 (t.cur_col - 1) }
  | `Arrow `Right, _ -> Some { t with cur_col = min 4 (t.cur_col + 1) }
  | `Arrow `Up, _ -> Some { t with cur_row = max 0 (t.cur_row - 1) }
  | `Arrow `Down, _ -> Some { t with cur_row = min n (t.cur_row + 1) }
  | `Delete, _ -> Some (remove_guess t)
  | _ -> Some t

let init ~metric ~rare rows =
  solved
    {
      rows;
      input = "";
      cur_row = List.length rows;
      cur_col = 0;
      rare;
      metric;
      tab = 0;
      msg = "";
      result = { candidates = [||]; ranked = [||]; probe = None };
    }
