(* Word lists, feedback scoring and ranking. *)

let split s = String.split_on_char '\n' s |> List.filter (fun w -> String.length w = 5)

(* The original answer list first, then the extra accepted guesses: index < n_answers is an answer. *)
let words = Array.of_list (split Words.answers @ split Words.allowed)
let n_answers = List.length (split Words.answers)
let n_words = Array.length words

let index =
  let h = Hashtbl.create n_words in
  Array.iteri (fun i w -> Hashtbl.replace h w i) words;
  h

let find w = Hashtbl.find_opt index (String.lowercase_ascii w)

(* Letters as 0..25, five per word. *)
let letters = Bytes.init (n_words * 5) (fun k -> Char.chr (Char.code words.(k / 5).[k mod 5] - 97))
let letter i j = Char.code (Bytes.unsafe_get letters ((i * 5) + j))

type mark = Grey | Yellow | Green

let mark_value = function Grey -> 0 | Yellow -> 1 | Green -> 2
let next = function Grey -> Yellow | Yellow -> Green | Green -> Grey

(* Marks encoded in base 3, tile 0 least significant. *)
let code marks = Array.fold_right (fun m acc -> (acc * 3) + mark_value m) marks 0

let counts = Array.make 26 0
let res = Array.make 5 0

(* The colours guess [g] would get if the answer were [a].  A letter is yellow only while the
   answer still has an unmatched copy of it, so repeated letters are marked as the game does. *)
let feedback g a =
  for j = 0 to 4 do
    let x = letter a j in
    if letter g j = x then res.(j) <- 2
    else begin
      res.(j) <- 0;
      counts.(x) <- counts.(x) + 1
    end
  done;
  for j = 0 to 4 do
    if res.(j) = 0 then begin
      let x = letter g j in
      if counts.(x) > 0 then begin
        res.(j) <- 1;
        counts.(x) <- counts.(x) - 1
      end
    end
  done;
  for j = 0 to 4 do
    counts.(letter a j) <- 0
  done;
  res.(0) + (3 * res.(1)) + (9 * res.(2)) + (27 * res.(3)) + (81 * res.(4))

let buckets = Array.make 243 0

(* Expected information, in bits, from guessing [g] when the answer is one of [cands]. *)
let entropy g cands =
  Array.fill buckets 0 243 0;
  Array.iter
    (fun a ->
      let k = feedback g a in
      buckets.(k) <- buckets.(k) + 1)
    cands;
  let n = float_of_int (Array.length cands) in
  Array.fold_left
    (fun h c ->
      if c = 0 then h
      else
        let p = float_of_int c /. n in
        h -. (p *. Float.log2 p))
    0. buckets

let repeats w =
  let rec go i = i < 5 && (String.index_from_opt w (i + 1) w.[i] <> None || go (i + 1)) in
  go 0

type row = { guess : string; marks : mark array }

type result = {
  candidates : int array;
  ranked : (int * float) array;  (** candidates, most informative first *)
  probe : (int * float) option;  (** a non-candidate that splits clearly better *)
}

(* Every answer for which each guess would have produced exactly the marks seen. *)
let candidates ~rare rows =
  let rows = List.filter_map (fun r -> Option.map (fun g -> (g, code r.marks)) (find r.guess)) rows in
  let pool = if rare then n_words else n_answers in
  let acc = ref [] in
  for a = pool - 1 downto 0 do
    if List.for_all (fun (g, c) -> feedback g a = c) rows then acc := a :: !acc
  done;
  Array.of_list !acc

let solve ~rare rows =
  let cands = candidates ~rare rows in
  let n = Array.length cands in
  (* With thousands of candidates, score against an even sample of them: close enough to rank by. *)
  let sample = if n <= 3000 then cands else Array.init 2000 (fun k -> cands.(k * n / 2000)) in
  let ranked = Array.map (fun a -> (a, entropy a sample)) cands in
  (* most bits first; among equals prefer common words, then alphabetical *)
  Array.stable_sort
    (fun (a, ha) (b, hb) ->
      match Float.compare hb ha with 0 -> compare (a >= n_answers, a) (b >= n_answers, b) | c -> c)
    ranked;
  let probe =
    if n <= 2 || n * n_words > 20_000_000 then None
    else begin
      let best = ref (snd ranked.(0) +. 0.15) and found = ref None in
      let is_cand = Array.make n_words false in
      Array.iter (fun a -> is_cand.(a) <- true) cands;
      for g = 0 to n_words - 1 do
        if not is_cand.(g) then begin
          let h = entropy g cands in
          if h > !best then begin
            best := h;
            found := Some (g, h)
          end
        end
      done;
      !found
    end
  in
  { candidates = cands; ranked; probe }

(* "raise:xxxyx": g or 2 for green, y or 1 for yellow, anything else grey. *)
let parse_row s =
  match String.split_on_char ':' s with
  | [ w; m ] when String.length w = 5 && String.length m = 5 -> (
      let w = String.lowercase_ascii w in
      match find w with
      | None -> Error (Printf.sprintf "%S is not in the word list" w)
      | Some _ ->
          let mark = function 'g' | 'G' | '2' -> Green | 'y' | 'Y' | '1' -> Yellow | _ -> Grey in
          Ok { guess = w; marks = Array.init 5 (fun j -> mark m.[j]) })
  | _ -> Error (Printf.sprintf "%S should look like raise:xxyxg" s)
