type 'a re =
  | E
  | L of 'a
  | U of 'a re * 'a re
  | C of 'a re * 'a re
  | S of 'a re
val has_eps : 'a re -> bool
val merge : 'a list -> 'a list -> 'a list
val pref : 'a re -> 'a list
val suff : 'a re -> 'a list
val prod : 'a list -> 'b list -> ('a * 'b) list
val fact : 'a re -> ('a * 'a) list
val build_regexp_from : string -> int re
val linearize : 'a re -> ('a * int) re * int
val nb_char : int
type 'a nfa = { term : bool array; delta : int list array array; }
val to_automaton : int re -> 'a nfa
val hat : int list array array -> bool array -> int -> bool array
val star : ('a -> int -> 'a) -> 'a -> string -> 'a
val accept : 'a nfa -> string -> bool
val process_line : 'a nfa -> string -> unit
val process : 'a nfa -> in_channel -> unit
val main : unit -> unit
