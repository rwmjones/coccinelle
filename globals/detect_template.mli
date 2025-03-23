val get_lexbuf : string -> (Lexing.lexbuf -> 'a) -> 'a

val type_or_ident :
    ('a -> bool (* idtok *)) ->
      ('a -> bool (* cctok *)) ->
	('a -> bool (* tempstart *)) ->
	  ('a -> bool (* tempend *)) ->
	    ('a -> bool (* star *)) ->
	      ('a -> bool (* opar *)) ->
		('a -> 'a) (* mark_ident + position info *) ->
		  ('a -> 'a) (* mark_type + position info *) ->
		    'a list -> 'a list
