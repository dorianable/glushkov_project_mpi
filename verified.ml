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

(* Union of two sorted lists assuming that both lists doesn't contain any duplicate : return  a sorted list*)
let merge l1 l2 =
  match l1,l2 with
  |[],_ -> l2
  |_,[] -> l1
  |hd1::tl1,hd2::tl2 -> let o1 = int_of_char hd1 in
    let o2 = int_of_char hd2 in
    if o1 < o2 then hd1::(merge tl1 l2) (*l1<l2 alphabetical order*)
      else if o1 > o2 then hd2::(merge l1 tl2) (*l2>l1 alphabetical order*)
        else hd1::(merge tl1 tl2) (*hd1=hd2*)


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
  (* todo *)

(* Transition function extended to set of states *)
let hat delta states c =
  (* todo *)

let star delta start u =
  (* todo *)

let accept a u =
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
