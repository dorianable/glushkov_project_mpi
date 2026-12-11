(* On suppose qu'aucune regexp vide ne sera nécessaire *)
let nb_char = 128

type 'a re =
  | E
  | L of 'a  (* '.' will be special *)
  | U of 'a re * 'a re
  | C of 'a re * 'a re
  | S of 'a re

(* has_esp : 'a re -> bool détermine si le language dénoté par la regexp en argument contient le mot vide*)
let rec has_eps = function
  | E -> true
  | L a -> false
  | U (e,f) -> (has_eps e)||(has_eps f)
  | C (e,f) -> (has_eps e)&&(has_eps f)
  | S _ -> true

(*supp_doublons : 'a list -> 'a list*)
let rec supp_doublons = function
   | []-> []
   | hd::tl -> if List.mem hd tl then supp_doublons tl else hd::(supp_doublons tl)

(* merge : 'a list -> 'a list -> 'a list fait l'union de deux listes en éliminant les doublons *)
let rec merge l1 l2 = supp_doublons l1@l2

(* pref : 'a re -> 'a list revoie les préfixes d'un language dénoté par une regexp*)
let rec pref = function
  | E -> []
  | L a -> [a]
  | U (e,f) -> merge (pref e) (pref f)
  | C (e,f) -> if has_eps e then merge (pref e) (pref f)
               else pref e
  | S e -> pref e

(* suff : 'a re -> 'a list renvoie les suffixes d'un language dénoté par une regexp*)
let rec suff = function
  | E -> []
  | L a -> [a]
  | U (e,f) -> merge (suff e) (suff f)
  | C (e,f) -> if has_eps f then merge (suff e) (suff f)
               else suff f
  | S e -> suff e

(* Fonction auxiliaire de 'prod'*)
(* associate : 'a->'b list -> 'a*'b list renvoie*)
(* associate a [p;q;r...] renvoie la liste [(a,p);(a,q);(a,r);...] *)
let rec associate a ls = match ls with
  | [] -> []
  | y::ys -> (a,y)::(associate a ys)

(* prod : 'a list-> 'b list -> 'a*'b list renvoie le produit cartésien de deux listes*)
let rec prod (l1:'a list) (l2:'b list) =
  match l1 with
    | [] -> []
    | x::xs -> (associate x l2)@(prod xs l2)

(* fact : 'a re -> 'a list *)
(* On renvoit une liste des facteurs de longueur 2 (du langage dénoté par la regexp donné en argument) *)
(* Les facteurs sont donnés sous forme de couple de deux 'a *)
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
  (* Pile contenant des regex *)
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
  (* En théorie, il ne devrait rester qu'un seul élement dans la pile à la fin, càd la regex qu'on cherche : *)
  Stack.top pile

(* linearize : 'a re -> ('a*int re)*int renvoie la regexp linéarisée et le nombre de lettres différentes dans cette nouvelle regexp *) 
(* Si la lettre 'a' est la position i de la regexp en argument, alors elle devient la lettre (a,i). L'indexation commence à 1 et on réserve la lettre (_,0) pour l'état initial *)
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
  new_rgx,!k

(* L'état initial sera toujours 0. Pour q un état et c dans [|0,nb_char-1|] alors delta.(q).(c) renvoie la liste des états accessibles depuis q par la transition c. *)
type 'a nfa = { term : bool array; delta : int list array array}

(* to_automaton : char re -> 'a nfa renvoie un automate non déterministe qui reconnait le language dénoté par la regexp en argument*)
let to_automaton regexp =
  let lre,n = linearize regexp in (*n est le nombre d'états nécessaires dans l'automate*)
  let pre = pref lre in
  let suf = suff lre in
  let fac = fact lre in
  let term = Array.make (n+1) false in (* on rajoute une case dans le tableau pour l'état initial "0", term.(i) = true ssi i comme état est terminal *)
  let delta = Array.make_matrix (n+1) nb_char [] in
  (* On utilise le principe de l'automate local mais on efface directement le marquage sinon on ne peut pas accéder aux cases de delta*)
  (* Si l'automate local avait une transition de (x,i) vers (y,j) alors la transition serait (y,j) donc on va construire un arc de l'état i vers l'état j par la transition y *)
  (* add_edge : int -> int -> int -> unit*)
  let add_edge q c q' =
      if not (List.mem q' delta.(q).(c)) then delta.(q).(c) <- q'::delta.(q).(c)
   in 
  (* Créer les transitions de l'état initial "0" vers les états qui sont dans le pre *)
  List.iter (fun (x,i) -> add_edge 0 (int_of_char x) i) pre;
  (* Créer les transitions de l'état i vers l'état j par y ssi le couple de ((_,i),(y,j)) est dans fac *)
  List.iter (fun ((x,i),(y,j)) -> add_edge i (int_of_char y) j) fac;
  (* Marquer les états suffixes en tant que terminaux, en incluant l'état "epsilon" si epsilon est présent dans la langue locale *)
  List.iter (fun (x,i) -> term.(i)<-true) suf;
  if has_eps regexp then term.(0) <- true;

  {term=term;delta=delta}

(* hat : int list array array -> bool array -> int -> int list telle que hat delta states c renvoie la liste des états accessibles par la transition c depuis les états marqués comme "true" dans states*)
let hat delta states c =
  let nb_etats = Array.length delta in
  let successeurs = ref [] in
  for i=0 to nb_etats-1 do
    if states.(i) then successeurs:= delta.(i).(c)@(!successeurs)
  done;
  !successeurs

(* accept : 'a nfa -> string -> bool indique si un mot est reconnu par un automate non déterminisite, par retour sur trace *)
let accept a u =
   let ns = Array.length a.term in
   let rec explore (word : string) (cs : 'a (*current state*)) = 
      let n = String.length word in
      if n=0 then a.term.(cs) (*il n'est plus possible d'avancer dans le nfa donc on vérifie si cette destination convient*)
      else 
         let departure = Array.make ns false in
         departure.(cs) <- true;
         let destinations = hat a.delta departure (int_of_char word.[0]) in
         let next_word = String.sub word 1 (n-1) in (*word sans la première lettre, équivalent à String.drop_first 1 word *)
         match destinations with
         | [] -> false
         |hd::tl -> explore next_word hd || List.exists (fun x -> explore next_word x) tl
   in explore u 0

(* process_line : 'a nfa -> string -> unit indique dans la sortue standard si le mot est reconnu par le nfa *)
let process_line a line =
  if accept a line then Printf.printf "\"%s\" : [TRUE] Belongs to the language denoted by the entered regexp\n%!" line
  else Printf.printf "\"%s\" : [FALSE] Outside of the language denoted by the entered regexp\n%!" line

(* process : 'a nfa -> in_channel -> unit vérifie si chaque mot de l'entrée standard est reconnu par le nfa *)
(* Taper "exit" permet de stopper le programme *)
let process (a: 'a nfa) (input: in_channel) =
  try
    let exit = ref false in
    while not !exit do
      let line = Stdlib.input_line input in
      if line="exit"
        then exit := true
        else process_line a line;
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
