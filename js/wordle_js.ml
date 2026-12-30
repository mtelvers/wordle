(* The interface in a browser, drawn in an xterm.js terminal that index.html creates as
   [window.wordleTerm].  Keys arrive as the bytes a terminal would send, so notty decodes
   them exactly as it does on a real terminal. *)

open Js_of_ocaml
open Wordle

let term : Js.Unsafe.any = Js.Unsafe.get Js.Unsafe.global "wordleTerm"
let call name args = ignore (Js.Unsafe.meth_call term name (Array.of_list (List.map Js.Unsafe.inject args)))
let size () = (Js.Unsafe.get term "cols", Js.Unsafe.get term "rows")

let draw t =
  let ((w, h) as dim) = size () in
  let buf = Buffer.create 8192 in
  Buffer.add_string buf "\027[?25l\027[H";
  Notty.Render.to_buffer buf Notty.Cap.ansi (0, 0) dim (View.render ~keys:View.keys_browser t (w, h));
  call "write" [ Js.string (Buffer.contents buf) ]

let unescape = Notty.Unescape.create ()

(* The key presses in [data], as decoded so far.  A tty driver turns the Enter key's CR into the
   LF notty expects (ICRNL); xterm.js has no driver, so do it here.  Empty input would tell
   notty the input had ended, so skip it. *)
let keys data =
  let b = Bytes.of_string (String.map (function '\r' -> '\n' | c -> c) data) in
  if Bytes.length b > 0 then Notty.Unescape.input unescape b 0 (Bytes.length b);
  let rec collect acc =
    match Notty.Unescape.next unescape with
    | `Key k -> collect (k :: acc)
    | `Await | `End -> List.rev acc
    | `Mouse _ | `Paste _ -> collect acc
  in
  collect []

(* xterm.js calls back with each input and resize, so the current state lives in this one cell;
   [View.handle] stays pure.  A browser can't be quit: Esc and Ctrl-C leave the state as it is. *)
let state = ref (View.init ~metric:Solver.Bits ~rare:false [])

let update f =
  state := f !state;
  draw !state

let () =
  let on_data data =
    update (fun t -> List.fold_left (fun t k -> Option.value (View.handle t k) ~default:t) t (keys (Js.to_string data)))
  in
  call "onData" [ Js.wrap_callback on_data ];
  call "onResize" [ Js.wrap_callback (fun _ -> draw !state) ];
  draw !state
