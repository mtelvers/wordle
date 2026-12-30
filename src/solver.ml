(* Word lists, feedback scoring and ranking. *)

let split s = String.split_on_char '\n' s |> List.filter (fun w -> String.length w = 5)

(* The original answer list first, then the extra accepted guesses: index < n_answers is an answer. *)
let answers = split Words.answers
let words = Array.of_list (answers @ split Words.allowed)
let n_answers = List.length answers
let n_words = Array.length words
let index = Array.to_seqi words |> Seq.map (fun (i, w) -> (w, i)) |> Hashtbl.of_seq

let find w = Hashtbl.find_opt index (String.lowercase_ascii w)

(* Letters as 0..25, five per word.  An int array rather than Bytes: it is as fast natively and
   becomes a plain array under js_of_ocaml, where Bytes access is several times slower. *)
let letters = Array.init (n_words * 5) (fun k -> Char.code words.(k / 5).[k mod 5] - 97)
let letter i j = Array.unsafe_get letters ((i * 5) + j)

type mark = Grey | Yellow | Green

let mark_value = function Grey -> 0 | Yellow -> 1 | Green -> 2
let next = function Grey -> Yellow | Yellow -> Green | Green -> Grey

(* Marks encoded in base 3, tile 0 least significant. *)
let code marks = Array.fold_right (fun m acc -> (acc * 3) + mark_value m) marks 0

(* [feedback] and [score] run up to ~10^8 times per ranking, so they work in these preallocated
   scratch arrays rather than allocating.  Not reentrant: call from one domain only. *)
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

type score = {
  bits : float;  (** expected information: entropy of the colour patterns *)
  left : float;  (** expected number of words still possible afterwards *)
}

(* How guessing [g] would split [cands], scaled to [n] words when [cands] is a sample of them. *)
let score ?n g cands =
  Array.fill buckets 0 243 0;
  Array.iter
    (fun a ->
      let k = feedback g a in
      buckets.(k) <- buckets.(k) + 1)
    cands;
  let m = float_of_int (Array.length cands) in
  let bits, sq =
    Array.fold_left
      (fun (h, sq) c ->
        if c = 0 then (h, sq)
        else
          let p = float_of_int c /. m in
          (h -. (p *. Float.log2 p), sq +. (p *. float_of_int c)))
      (0., 0.) buckets
  in
  let scale = match n with Some n -> float_of_int n /. m | None -> 1. in
  { bits; left = sq *. scale }

type metric = Bits | Left

(* Negative when [a] is the better guess. *)
let compare_score metric a b =
  match metric with Bits -> Float.compare b.bits a.bits | Left -> Float.compare a.left b.left

(* A guess that can't be the answer must beat the best one that can by this much to be suggested. *)
let clearly_better metric s best =
  match metric with Bits -> s.bits > best.bits +. 0.15 | Left -> s.left < best.left *. 0.9

let repeats w =
  let rec go i = i < 5 && (String.index_from_opt w (i + 1) w.[i] <> None || go (i + 1)) in
  go 0

type row = { guess : string; marks : mark array }

type result = {
  candidates : int array;
  ranked : (int * score) array;  (** candidates, best guess first *)
  probe : (int * score) option;  (** a non-candidate that splits clearly better *)
}

(* Every answer for which each guess would have produced exactly the marks seen. *)
let candidates ~rare rows =
  let rows = List.filter_map (fun r -> Option.map (fun g -> (g, code r.marks)) (find r.guess)) rows in
  let pool = if rare then n_words else n_answers in
  Seq.init pool Fun.id |> Seq.filter (fun a -> List.for_all (fun (g, c) -> feedback g a = c) rows) |> Array.of_seq

(* The best word that can't be the answer, if it is clearly better than [top], the best that can. *)
let find_probe metric cands top =
  let is_cand = Hashtbl.of_seq (Seq.map (fun a -> (a, ())) (Array.to_seq cands)) in
  let better (g, s) (f, sf) = if compare_score metric s sf < 0 then (g, s) else (f, sf) in
  Seq.init n_words Fun.id
  |> Seq.filter (fun g -> not (Hashtbl.mem is_cand g))
  |> Seq.map (fun g -> (g, score g cands))
  |> Seq.filter (fun (_, s) -> clearly_better metric s top)
  |> Seq.fold_left (fun best x -> Some (Option.fold ~none:x ~some:(better x) best)) None

let solve ?(metric = Bits) ~rare rows =
  let cands = candidates ~rare rows in
  let n = Array.length cands in
  (* With thousands of candidates, score against an even sample of them: close enough to rank by. *)
  let sample = if n <= 3000 then cands else Array.init 2000 (fun k -> cands.(k * n / 2000)) in
  let ranked = Array.map (fun a -> (a, score ~n a sample)) cands in
  (* best first; among equals prefer common words, then alphabetical *)
  Array.stable_sort
    (fun (a, sa) (b, sb) ->
      match compare_score metric sa sb with 0 -> compare (a >= n_answers, a) (b >= n_answers, b) | c -> c)
    ranked;
  let probe = if n <= 2 || n * n_words > 20_000_000 then None else find_probe metric cands (snd ranked.(0)) in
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
