(* Detect templates at the character level, to make it language independent *)

(* ---------------------------------------------------------------- *)
let template_start_char = Char.chr 243
let template_end_char = Char.chr 244

(* ---------------------------------------------------------------- *)
(* helpers *)

let string_to_chars s =
  let res = ref [] in
  String.iter (fun c -> res := c :: !res) s;
  List.rev !res

let chars_to_string cs =
  let b = Bytes.create (List.length cs) in
  List.iteri (fun i x -> Bytes.set b i x) cs;
  Bytes.to_string b

(* ---------------------------------------------------------------- *)
(* templates *)

type stack = Paren of char | TempStart of int

let whitespace x = x = ' ' || x = '\t' || x = '\n'

let find_template str =
  let cb = Bytes.of_string str in
  let rec loop i stack prev = function
      (('(' | '[' | '{') as c) :: cs -> loop (i+1) (Paren c :: stack) c cs
    | (')' as c) :: cs ->
	(match stack with
	  (Paren '(') :: rest | rest -> loop (i+1) rest c cs)
    | (']' as c) :: cs ->
	(match stack with
	  (Paren '[') :: rest | rest -> loop (i+1) rest c cs)
    | ('}' as c) :: cs ->
	(match stack with
	  (Paren '{') :: rest | rest -> loop (i+1) rest c cs)
    | '<' :: ((a::_) as cs)
      when not(whitespace prev) || not(whitespace a) ->
	loop (i+1) ((TempStart i) :: stack) '<' cs
    | '>' :: ((a::_) as cs)
      when not(whitespace prev) || not(whitespace a) ->
	(match stack with
	  (TempStart start) :: rest ->
	    Bytes.set cb start template_start_char;
	    Bytes.set cb i template_end_char;
	    loop (i+1) rest '>' cs
	| rest -> loop (i+1) rest '>' cs)
    | x :: xs -> loop (i+1) stack x xs
    | [] -> () in
  loop 0 [] ' ' (string_to_chars str);
  Bytes.to_string cb

let read_all_lines i =
  let acc = ref [] in
  let rec loop _ =
    let l = input_line i in
    acc := l :: !acc;
    loop() in
  (try loop() with End_of_file -> ());
  String.concat "\n" (List.rev !acc)

let get_lexbuf file fn =
  if !Flag.c_plus_plus <> Flag.Off
  then
    Common.with_open_infile file
      (fun channel ->
	let str = find_template(read_all_lines channel) in
	fn (Lexing.from_string str))
  else
    Common.with_open_infile file
      (fun channel -> fn (Lexing.from_channel channel))

(* --------------------------------------------------------------- *)

let type_or_ident idtok cctok tempstart tempend star opar mark_ident mark_type toks =
  let rec outer acc = function
      [] -> acc
    | x::xs ->
	if cctok x
	then
	  let (revident,marker,rest) = start_idident [] (x::xs) in
	  outer (revident @ marker :: acc) rest
	else if idtok x
	then
	  let (revident,marker,rest) = start_ccident [] (x::xs) in
	  outer (revident @ marker :: acc) rest
	else outer (x :: acc) xs
  and start_idident acc = function
      [] -> failwith "incomplete identifier"
    | x::xs -> (* must be an idtok after a :: *)
	start_ccident (x :: acc) xs
  and start_ccident acc = function
      [] -> failwith "not possible"
    | x::xs ->
	if cctok x
	then start_idident (x :: acc) xs
	else if tempstart x
	then
	  let (revtem,rest) = search_template 1 x [] xs in
	  start_ccident (revtem @ acc) rest
	else (* done *)
	  let acc = x :: acc in
	  (match xs with
	    [] -> (* impossible? *) (acc, mark_ident x, [])
	  | r::rs ->
	      if opar r
	      then (acc, mark_ident x, xs)
	      else if idtok r
	      then (acc, mark_type x, xs)
	      else if star r
	      then (acc, mark_type x, xs)
	      else (* what if it is a comma? *)
		(acc, mark_ident x, xs))
  and search_template n front acc = function
      [] -> (acc,[])
    | x::xs ->
	if tempend x
	then
	  (if n = 1
	  then
	    let args = outer [] (List.rev acc) in
	    (x :: args @ front :: acc, xs)
	  else search_template (n-1) front (x :: acc) xs)
	else search_template n front (x :: acc) xs in
  List.rev (outer [] toks)
