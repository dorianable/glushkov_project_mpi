(* No empty regexp will ever be needed. Letter type `'a` will be
   either `char` or `char * int` for letter with marks *)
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

let rec merge l1 l2 = match l1 with
  | [] -> l2
  | x::xs -> if List.mem x l2
             then merge xs l2
             else x::(merge xs l2)


(* Letter sets will be small so we use sorted lists to store them *)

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

(* Fonction auxiliaire de 'prod' *)
(* Soit ls = [p;q;r;...], on renvoit la liste [(a,p);(a,q);(a,r);...] *)
let rec associate (a: 'a) (ls:'b list)= match ls with
  | [] -> []
  | y::ys -> (a,y)::(associate a ys)

(* Soit l1 = [a;b;c;...] et l2 = [p;q;r;...], on renvoit la liste produit : [(a,p);(a,q);...;(b,p);(b,q);...] *)
let rec prod (l1:'a list) (l2:'b list) =
  match l1 with
    | [] -> []
    | x::xs -> (associate x l2)@(prod xs l2)

(* On renvoit une liste des facteurs*)
let rec fact = function
  | E -> []
  | L a -> []
  | U (e,f) -> merge (fact e) (fact f)
  | C (e,f) -> merge (merge (fact e) (fact f)) (prod (suff e) (pref f))
  | S e -> merge (fact e) (prod (suff e) (pref e))

(*
  @ : concaténation
  | : alternative
  * : étoile de Kleene
*)
(* String 'strexp' en écriture postfixe, supposée sans erreur syntaxique *)
(* On renvoit la regex associée à ce string *)
let build_regexp_from (strexp: string) =
  let pile = Stack.create () in
  for i=0 to String.length strexp - 1  do
    (* Concaténation *)
    if strexp.[i] = '@' then begin
      let y = Stack.pop pile in
      let x = Stack.pop pile in
      Stack.push (C(x,y)) pile
    end
    (* Réunion*)
    else if strexp.[i] = '|' then begin
      let y = Stack.pop pile in
      let x = Stack.pop pile in
      Stack.push (U(x,y)) pile
    end
    (* Étoile *)
    else if strexp.[i] = '*' then begin
      let x = Stack.pop pile in
      Stack.push (S x) pile
    end
    (* Lettre *)
    else Stack.push (L strexp.[i]) pile
  done;
  (* En théorie, il ne devrait rester qu'un seul élement dans la pile : la regex qu'on cherche *)
  Stack.top pile
  
  
(* Letter `a` at position `i` will become a new letter `(a, i)` over a
   new (char * int) alphabet, with indexes starting at `1`. Return
   linearized expression as well as the number of new letters. Letter
   (_, 0) will used for the start state. *)
let linearize regexp =
  let k = ref 0 in
  let rec explore exp = 
    match exp with
    |E->E
    |L a -> k:= 1+(!k); L (a,!k)
    |U (e1,e2) -> 
              let e1' = explore e1 in
              let e2' = explore e2 in
              U(e1',e2')
    |C (e1,e2) ->
              let e1' = explore e1 in
              let e2' = explore e2 in
              C(e1',e2')
    |S e -> S (explore e)
  in
  let new_rgx = explore regexp in
  new_rgx,!k (*!k is the number of states needed*)

let nb_char = 128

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
   let delta = Array.make_matrix (n+1) nb_char [] in
   let add_edge (q:int) (c:int) (q':int) =
      if not (List.mem q' delta.(q).(c)) then delta.(q).(c) <- q'::delta.(q).(c)
   in 
   List.iter (fun x,i -> add_edge 0 (int_of_char x) i) pre;
   List.iter (fun (x,i),(y,j) -> add_edge i (int_of_char y) j) fac;
   List.iter (fun x,i -> term.(i)<-true ) suf; if has_eps regexp then term.(0) = true;
   {term=term;delta=delta}

(* Transition function extended to set of states *)
let hat (delta: int list array array) (states: bool array) (c: int) =
  let nb_etats = Array.length delta in
  let successeurs = Array.make nb_etats false in
  for i=0 to nb_etats-1 do
    (* Pour chaque état (a,i) , on marque ses successeurs dans l'array 'successeurs' *)
    if states.(i) then List.iter (fun x -> successeurs.(x) <- true) delta.(i).(c)
  done;
  successeurs

let star (delta:'a->int->'a) (start:'a) (u:string) =
  let n = String.length u in
  let current_state = ref start in
  for i=0 to (n-1) do
     current_state := delta !current_state (int_of_char u.[i])
   done;
   !current_state

let accept (a:'a nfa) (u:string) =
  (* todo *)

let process_line a line =
  (* todo *)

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
