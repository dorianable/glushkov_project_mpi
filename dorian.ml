(* No empty regexp will ever be needed. Letter type `'a` will be
   either `char` or `char * int` for letter with marks *)
let nb_char = 128

type 'a re =
  | E
  | L of 'a  (* '.' will be special *)
  | U of 'a re * 'a re
  | C of 'a re * 'a re
  | S of 'a re

(* Check if language contains epsilon *)
let rec has_eps = function
  | E -> true
  | L a -> false
  | U (e,f) -> (has_eps e)||(has_eps f)
  | C (e,f) -> (has_eps e)&&(has_eps f)
  | S _ -> true

let rec supp_doublons = function
   | []-> []
   | hd::tl -> if List.mem hd tl then supp_doublons tl else hd::(supp_doublons tl)

let merge l1 l2 =
   let rec aux = function
   | [] -> l2
   | x::xs -> if List.mem x l2
             then merge xs l2
             else x::(merge xs l2)
   in supp_doublons aux l1

let _merge l1 l2 = 
   let l3 = supp_doublons l2 in
   let rec aux = function
   | [] -> l3
   | x::xs -> if List.mem x l3
             then merge xs l3
             else x::(merge xs l3)
   in aux (supp_doublons l1)

(* Letter sets will be small so we use sorted lists to store them *)

let rec _pref = function
  | E -> []
  | L a -> [a]
  | U (e,f) -> merge (pref e) (pref f)
  | C (e,f) -> if has_eps e then merge (pref e) (pref f)
               else pref e
  | S e -> pref e

let pref regexp = 
   let counted = Array.make nb_char false in (*counted.(i) = true iff char_of_int(i) has already be counted in pref list*)
   (*aux : 'a re -> 'a list return the list of pref without any duplicate*)
   let rec aux = function
   | E -> []
   | L a -> let id = int_of_char(a) in
            if not counted.(id) then begin
            counted.(id)<- true; [a] 
            end
            else []
   | U (e,f) -> merge (pref e) (pref f)
   | C (e,f) -> if has_eps e then merge (pref e) (pref f)
                  else pref e
   | S e -> pref e 
   in
   aux regexp

let suf regexp = 
   let counted = Array.make nb_char false in (*counted.(i) = true iff char_of_int(i) has already be counted in suff list*)
   (*aux : 'a re -> 'a list return the list of suff without any duplicate*)
   let rec aux = function
   | E -> []
   | L a -> let id = int_of_char(a) in
            if not counted.(id) then begin
            counted.(id)<- true; [a] 
            end
            else []
   | U (e,f) -> merge (pref e) (pref f)
   | C (e,f) -> if has_eps f then merge (pref e) (pref f)
                  else pref f
   | S e -> pref e 
   in
   aux regexp

let rec _suff = function
  | E -> []
  | L a -> [a]
  | U (e,f) -> merge (suff e) (suff f)
  | C (e,f) -> if has_eps f then merge (suff e) (suff f)
               else suff f
  | S e -> suff e

let rec prod l1 l2 =
  (* todo *)

let rec fact = function
  (* todo *)

let build_regexp_from strexp =
  (* todo *)

(* Letter `a` at position `i` will become a new letter `(a, i)` over a
   new (char * int) alphabet, with indexes starting at `1`. Return
   linearized expression as well as the number of new letters. Letter
   (_, 0) will used for the start state. *)
let linearize regexp =
  let k = ref 0 in
  let rec explore exp = 
    match exp with
    |E->E
    |L a -> k:= 1+!k; L (a,!k)
    |U (e1,e2) -> U (explore e1,explore e2)
    |C (e1,e2) -> C (explore e1,explore e2)
    |S e -> S (explore e)
  in
  (explore regexp),!k (*!k is the number of states needed*)

(* Start state will always be 0 *)
type 'a nfa = {
  term : bool array;
  (* delta.(q).(c) : states q' with (q, c, q') \in \Delta *)
  delta : int list array array
}

(* Return local automate from linearize regexp *)
let to_automaton regexp =
   let lre,n = linearize regexp in 
   let pre = pref lre in
   let suf = suff lre in
   let fac = fact lre in
   let term = Array.make (n+1) false in (*|Q| = |Sigma_hat U {epsilon}| = |Sigma_hat|+1 and n=|Sigma_hat|, term.(i) = true iff i as a state is final*)
   let delta = Array.make_matrix (n+1) n [] in
   let add_edge (q:int) (c:int) (q':int) =
      if not List.mem q' delta.(q).(c) then delta.(q).(c) <- q'::delta.(q).(c)
   in 
   List.iter (fun x,i -> add_edge 0 (int_of_char x) i) pre;
   List.iter (fun (x,i),(y,j) -> add_egde i (char_of_int y) j) fac;
   List.iter (fun x,i -> term.(i)<-true ) suf; if has_eps regexp then term.(0) = true;
   {term=term;delta=delta}
  

(* Transition function extended to set of states *)
let hat (delta: int list array array) (states: bool array) (c: int) =
  let nb_etats = Array.length delta in
  let successeurs = ref [] in
  for i=0 to nb_etats-1 do
    if states.(i) then successeurs:= delta.(i).(c)@!successeurs
  done;
  !successeurs

let star (delta:'a->int->'a) (start:'a) (u:string) =
  let n = String.length u in
  let current_state = ref start in
  for i=0 to (n-1) do
     current_state := delta !current_state (int_of_char u.[i])
   done;
   !current_state

let accept a u =
   let ns = Array.length a.term in
   (*explore : string -> 'a -> bool)
   let rec explore (word : string) (cs : 'a (*current state*)) = 
      let n = String.length word in
      if n=0 then a.term.(cs)
      else 
         let departure = Array.make ns false in
         departure.(cs) <- true;
         let destinations = hat a.delta departure (int_of_char word.[0]) in
         let next_word = String.drop_first 1 word in (*word without the first byte*)
         match destinations with
         | [] -> false
         |hd::tl -> explore next_word hd || List.exists (fun x -> explore next_word x) tl
   in explore u 0
   

let process_line a line =
  if accept a line then Printf.printf "%s is in the language denoted by the entered regexp\n" line
  else Printf.printf "%s is not in the language denoted by the entered regexp\n" line

(* Read input, line by line *)
let process a input =
  try
    while true do
      let line = Stdlib.input_line input in
      process_line a line
    done
  with End_of_file -> ()

let main () =
  (* Vérifie que l'expression régulière est bien présente en premier
     argument. Sinon, on affiche un message indiquant comment utiliser
     ce programme et on quitte avec un code d'erreur de `1`. *)
  let argc = Array.length Sys.argv in
  if argc < 2 || argc > 3 then begin
    Printf.printf "usage : %s regex [file]\n%!" Sys.argv.(0);
    exit 1
  end;
  (* S'il y a un deuxième argument c'est qu'il faut lire dans ce
     fichier, sinon, on utilise l'entrée standard. *)
  let input =
    if (argc = 3) then begin
      Stdlib.open_in Sys.argv.(2)
    end else
      Stdlib.stdin
  in
  Printf.printf
    "* Regexp you entered is '%s'\n* Reading from %s\n\n%!"
    Sys.argv.(1)
    (if argc = 3 then Sys.argv.(2) else "stdin");

  let r = build_regexp_from Sys.argv.(1) in
  let a = to_automaton r in
  process a input;

  if argc = 3 then Stdlib.close_in input

let () = main ()


(* test 1 github vscode Vat1n *)
