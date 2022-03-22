(*
 * This file is part of Coccinelle, licensed under the terms of the GPL v2.
 * See copyright.txt in the Coccinelle source code for more information.
 * The Coccinelle source code can be obtained at http://coccinelle.lip6.fr
 *)

type regexp =
    Pcre of int (* Pcre.regexp *)
  | Str of Str.regexp

type subst =
  PcreSubst of int (* Pcre.subst *)
| StrSubst of string

(* A table is used because PCRE regular expressions are not comparable.
They sit in constraints of rule_elems that get bound to exists v variables
in the matching process.  It would be expensive to strip them at runtime,
and complex to strip them statically, because both stripped and unstripped
versions would be needed in cocci_vs_c.  So instead we just replace them by
integers, which are comparable. *)

let pcre_table = Hashtbl.create 101
let pcre_ctr = ref 0

let pcresubst_table = Hashtbl.create 101
let pcresubst_ctr = ref 0

let pcre_support = ref true

let string_of_error e =
  match e with
    Pcre.Partial            -> "PCRE: Partial"
  | Pcre.BadPartial         -> "PCRE: BadPartial"
  | Pcre.BadPattern (re, i) -> "PCRE: BadPattern: " ^ re ^ " " ^ string_of_int i
  | Pcre.BadUTF8            -> "PCRE: BadUTF8"
  | Pcre.BadUTF8Offset      -> "PCRE: BadUTF8Offset"
  | Pcre.MatchLimit         -> "PCRE: MatchLimit"
  | Pcre.RecursionLimit     -> "PCRE: RecursionLimit"
  | Pcre.InternalError(e)   -> "PCRE: InternalError " ^ e

let regexp string =
  if !pcre_support
  then
    begin
      let c = !pcre_ctr in
      pcre_ctr := !pcre_ctr + 1;
      begin
        try
          Hashtbl.add pcre_table c (Pcre.regexp string);
        with Pcre.Error e -> failwith (string_of_error e)
      end;
      Pcre c
    end
  else Str (Str.regexp string)

let subst string =
  if !pcre_support
  then
    begin
      let c = !pcresubst_ctr in
      pcresubst_ctr := !pcresubst_ctr + 1;
      begin
        try
          Hashtbl.add pcresubst_table c (Pcre.subst string);
        with Pcre.Error e -> failwith (string_of_error e)
      end;
      PcreSubst c
    end
  else StrSubst string

let string_match regexp string =
  match regexp with
      Pcre regexp ->
	let regexp = Hashtbl.find pcre_table regexp in
	Pcre.pmatch ~rex:regexp string
    | Str regexp ->
      try
	ignore(Str.search_forward regexp string 0);
	true
      with _ -> false

let replace regexp subst s =
  match (regexp, subst) with
    Pcre regexp, PcreSubst subst ->
	let regexp = Hashtbl.find pcre_table regexp in
	let subst = Hashtbl.find pcresubst_table subst in
        Pcre.replace ~rex:regexp ~itempl:subst s
  | Str regexp, StrSubst subst ->
     Str.global_replace regexp subst s
   | _ -> failwith "Incompatible regexp and substitution"
