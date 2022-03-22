type regexp
type subst
val pcre_support : bool ref
val regexp : string -> regexp
val subst : string -> subst
val string_match : regexp -> string -> bool
val replace : regexp -> subst -> string -> string
