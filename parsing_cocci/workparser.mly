/*
 * This file is part of Coccinelle, licensed under the terms of the GPL v2.
 * See copyright.txt in the Coccinelle source code for more information.
 * The Coccinelle source code can be obtained at https://coccinelle.gitlabpages.inria.fr/website
 */
%{
%}

%token EOF

%token TRuleName TNothing TForall TExists

%token<Data.clt> Tchar Tshort Tint Tdouble Tfloat Tcomplex Tlong
%token<Data.clt> Tsize_t Tssize_t Tptrdiff_t
%token<Data.clt> Tvoid Tstruct Tunion Tenum Tclass
%token<Data.clt> TPrivate TProtected TPublic
%token<Data.clt> Ttypename
%token<Data.clt> Tunsigned Tsigned
%token<Data.clt> TautoType
%token<Data.clt> TUsing
%token<Data.clt> TNamespace

%token<Data.clt> Talignas Tstatic Tauto Tregister Textern Tinline Ttypedef
%token<Data.clt> Tconst Tvolatile
%token<string * Data.clt> Tattr TAttrArg

%token <Data.clt> TVAEllipsis
%token <Data.clt> TIf TElse TWhile TFor TDo TSwitch TCase TDefault TReturn
%token <Data.clt> TBreak TContinue TGoto TSizeof TFunDecl TFunProto TNew Tdelete
%token <string * Data.clt> TTypeof
%token <Data.clt> Tdecimal Texec
%token <string * Data.clt> TIdent TDeclarerId TIteratorId TSymId
%token <Data.clt> TAttr_

%token <Parse_aux.midinfo>       TMetaId
%token <Parse_aux.cstrinfo>        TMetaFunc TMetaLocalFunc
%token <Parse_aux.cstrinfo>        TMetaIterator TMetaDeclarer
%token <Parse_aux.assignOpinfo>  TMetaAssignOp TMetaType
%token <Parse_aux.binaryOpinfo>  TMetaBinaryOp
%token <Parse_aux.expinfo>       TMetaErr
%token <Parse_aux.cstrinfo>          TMetaParam TMetaStm
%token <Parse_aux.cstrinfo>          TMetaInit TMetaDecl TMetaField TMeta
%token <Parse_aux.cstrinfo>          TMetaAttribute
%token <Parse_aux.list_info>     TMetaParamList TMetaExpList TMetaInitList
%token <Parse_aux.list_info>     TMetaFieldList TMetaStmList TMetaDParamList
%token <Parse_aux.typed_expinfo_bitfield> TMetaExp
%token <Parse_aux.typed_expinfo> TMetaIdExp TMetaLocalIdExp
%token <Parse_aux.typed_expinfo> TMetaGlobalIdExp TMetaConst

%token <Data.clt> TEllipsis TOEllipsis TCEllipsis TPOEllipsis TPCEllipsis
%token <Data.clt> TWhen TWhenTrue TWhenFalse TAny TStrict TLineEnd

%token <Data.clt> TWhy TOPar TCPar TInf3 TSup3
%token <Data.clt> TTemplateStart TTemplateEnd
%token <string * Data.clt> TOPar0 TMid0 TAnd0 TCPar0 TBang

%token <string * Data.clt> TIncludeL TIncludeNL TIncludeAny
%token <Data.clt * token> TDefine TUndef
%token <Data.clt * token * token * string * Data.clt> TPragma
%token <Data.clt> TInclude
%token <Data.clt * token * int * int> TDefineParam

%token <Data.clt> TInc TDec

%token <string * Ast_cocci.isWchar * Data.clt> TString TChar
%token <string * Data.clt> TFloat TInt
%token <string * string (*n*) * string (*p*) * Data.clt> TDecimalCst

%token <string * Data.clt> TAndLog TOrLog TOr TAnd TXor TNotEq
%token <Data.clt> TEqEq
%token <Ast_cocci.logicalOp * Data.clt> TLogOp /* TInf TSup TInfEq TSupEq */
%token <Ast_cocci.arithOp * Data.clt>   TShLOp TShROp  /* TShl TShr */
%token <Ast_cocci.arithOp * Data.clt>   TDmOp  /* TDiv TMod TMin TMax */
%token <Data.clt> TPlus TMinus
%token <string * Data.clt> TTilde TMul

%token <string * Data.clt> TOBrace TCBrace TOCro TCCro TOCroCro

%token <Data.clt> TPtrOp TColonColon

%token <Data.clt> TEq TDot TComma
%token <Ast_cocci.arithOp * Data.clt> TOpAssign

%token <string * Data.clt> TDotDot TPtVirg

%token TAnIdent TATypeName

%token TInvalid

/* operator precedence */
%nonassoc TIf
%nonassoc TElse

%left TOrLog
%left TAndLog
%left TOr
%left TXor
%left TAnd
%left TEqEq TNotEq
%left TLogOp /* TInf TSup TInfEq TSupEq */
%left TShLOp TShROp /* TShl TShr */
%left TPlus TMinus TMetaBinaryOp
%left TMul TDmOp /* TDiv TMod TMin TMax */

/*
%start reinit
%type <unit> reinit
*/

%start minus_main
%type <unit> minus_main

%%

minus_main: minus_body EOF {()}

minus_body:
  fundecl                {()}

// -----------------------------------------------------------------------------------

// FUNCTIONS

funproto:
  s=ioption(storage) i=ioption(Tinline) t=ctype TFunProto id=fn_ident
    lp=TOPar arglist=arg_list(name_opt_decl) rp=TCPar pt=TPtVirg {()}
| i=Tinline s=storage t=ctype
    TFunProto id=fn_ident lp=TOPar arglist=arg_list(name_opt_decl) rp=TCPar pt=TPtVirg {()}

fundecl:
  f = single_fundecl {()}
| s = close_boolean_statement(fundecl) {()}

single_fundecl:
  f=fninfo TFunDecl i=fn_ident lp=TOPar arglist=arg_list(decl) rp=TCPar endar=attr_list
    lb=TOBrace b=fun_start rb=TCBrace {()}

fninfo:
    /* empty */ {()}
  | storage  fninfo {()}
  | t=ctype r=fninfo_nt {()}
  | Tinline  fninfo {()}

fninfo_nt:
    /* empty */ {()}
  | storage  fninfo_nt {()}
  | Tinline  fninfo_nt {()}

fun_start:
  fun_after_stm  {()}

fun_after_stm:
  /* empty */                  {()}
| stm_dots fun_after_dots      {()}
| decl_statement fun_after_stm {()}

fun_after_dots:
  /* empty */                  {()}
| TNothing fun_after_exp       {()}
| expr fun_after_exp           {()}
| decl_statement_expr fun_after_stm {()}

fun_after_exp:
  /* empty */                  {()}
| stm_dots fun_after_dots      {()}

/* hack to allow mixing statements and expressions in an or */
fun_after_dots_or:
  /* empty */                  {()}
| TNothing fun_after_exp_or    {()}
| expr fun_after_exp_or        {()}
| decl_statement_expr fun_after_stm {()}

fun_after_exp_or:
  /* empty */                  {()}
| stm_dots fun_after_dots      {()}

// ...

stm_dots:
  TEllipsis w=list(whenppdecs) {()}
| TOEllipsis w=list(whenppdecs) b=nest_start c=TCEllipsis {()}
| TPOEllipsis w=list(whenppdecs) b=nest_start c=TPCEllipsis {()}

decl_list(decl):
  empty_list_start(one_dec(decl),TEllipsis) {()}

one_dec(decl):
  decl  {()}
| TMetaParamList {()}

whenppdecs: w=whens(when_start,rule_elem_statement,any_strict) {()}

whens(when_grammar,simple_when_grammar,any_strict):
    t=TWhen e=TNotEq w=when_grammar TLineEnd  {()}
  | t=TWhen e=TEq w=simple_when_grammar TLineEnd {()}
  | t=TWhen l=comma_list(any_strict) TLineEnd {()}
  | t=TWhenTrue ee=TNotEq e = eexpr TLineEnd  {()}
  | t=TWhenFalse ee=TNotEq e = eexpr TLineEnd {()}

when_start:
  expr toplevel_after_exp {()}
| decl_statement toplevel_after_stm {()}

toplevel_seq_startne(after_dots_init):
  a=stm_dots_ell b=after_dots_init           {()}
| a=stm_dots_nest b=after_dots_init           {()}
| a=stm_dots_nest                      {()}
| expr toplevel_after_exp            {()}
| decl_statement_expr toplevel_after_stm  {()}

%inline stm_dots_ell:
  a=TEllipsis w=list(whenppdecs) {()}

%inline stm_dots_nest:
  a=TOEllipsis w=list(whenppdecs) b=nest_start c=TCEllipsis    {()}
| a=TPOEllipsis w=list(whenppdecs) b=nest_start c=TPCEllipsis  {()}

toplevel_seq_start(after_dots_init):
  stm_dots after_dots_init           {()}
| expr toplevel_after_exp            {()}
| decl_statement_expr toplevel_after_stm  {()}

toplevel_after_exp:
  /* empty */                        {()}
| stm_dots toplevel_after_dots       {()}

toplevel_after_dots:
  /* empty */                        {()}
| TNothing toplevel_after_exp        {()}
| expr toplevel_after_exp            {()}
| decl_statement_expr toplevel_after_stm  {()}

toplevel_after_stm:
  /* empty */                        {()}
| stm_dots toplevel_after_dots       {()}
| decl_statement toplevel_after_stm  {()}
| expr toplevel_after_exp            {()}

rule_elem_statement:
  no_decl_var(TPtVirg) {()}
| option(expr) TPtVirg {()}
| TReturn eexpr TPtVirg {()}
| TReturn TPtVirg {()}
| TBreak TPtVirg {()}
| TContinue TPtVirg {()}
| s = close_boolean_statement(rule_elem_statement) {()}

any_strict:
    TAny    {()}
  | TStrict {()}
  | TForall {()}
  | TExists {()}

// <... ...>

nest_start:
  nest_after_dots  {()}

nest_after_dots:
  decl_statement_expr nest_after_stm {()}
| TNothing nest_after_exp       {()}
| expr nest_after_exp           {()}

nest_after_stm:
  /* empty */                   {()}
| stm_dots nest_after_dots      {()}
| decl_statement nest_after_stm {()}

nest_after_exp:
  /* empty */                   {()}
| stm_dots nest_after_dots      {()}

// -----------------------------------------------------------------------------------

// TYPES

// top structure

ctype:
  full_ctype_and_ptr(all_basic_types)
| full_ctype_and_ptr(signed_or_unsigned) {()}
| lp=TOPar0 t=midzero_list(ctype,ctype) rp=TCPar0 {()}
| lp=TOPar0 t=andzero_list(ctype,ctype) rp=TCPar0 {()}

full_ctype_and_ptr(ty):
  cv1=const_vol_attr_list t=ty cv2=const_vol_attr_list m=list(mul) {()}
| cv1=const_vol_attr_list t=ty cv2=const_vol_attr_list m=TAnd      {()}
| cv1=const_vol_attr_list t=ty cv2=const_vol_attr_list m=TAndLog   {()}

ctype_only_signable:
  full_ctype_and_ptr(all_basic_types_signable) {()}
| lp=TOPar0 t=midzero_list(ctype_only_signable,ctype_only_signable) rp=TCPar0 {()}
| lp=TOPar0 t=andzero_list(ctype_only_signable,ctype_only_signable) rp=TCPar0 {()}

ctype_only_non_signable:
  full_ctype_and_ptr(all_basic_types_non_signable) {()}
| lp=TOPar0 t=midzero_list(ctype_only_non_signable,ctype_only_non_signable) rp=TCPar0 {()}
| lp=TOPar0 t=andzero_list(ctype_only_non_signable,ctype_only_non_signable) rp=TCPar0 {()}

ctype_without_braces:
  full_ctype_and_ptr(all_basic_types_without_braces)
| full_ctype_and_ptr(signed_or_unsigned) {()}
| lp=TOPar0 t=midzero_list(ctype,ctype) rp=TCPar0 {()}
| lp=TOPar0 t=andzero_list(ctype,ctype) rp=TCPar0 {()}

const_vol_attr_list:
  /* empty */ {()}
| Tconst const_vol_attr_list {()}
| Tvolatile const_vol_attr_list {()}
| attr const_vol_attr_list {()}

mul: a=TMul b=const_vol_attr_list {()}

%inline
attr_list:
                            {()}
 | a=attr f=full_attr_list  {()}

full_attr_list:
                            {()}
 | a=attr f=full_attr_list  {()}

attr:
   attr_arg {()}
 | TAttr_ TOPar TOPar eexpr_list_option TCPar TCPar {()}
 | TOCroCro eexpr_list_option TCCro TCCro {()}
 | TOCroCro TUsing TATypeName fullident TDotDot eexpr_list_option TCCro TCCro {()}

attr_arg:
   Tattr {()}
 | TAttrArg TOPar eexpr_list_option TCPar {()}
 | TMetaAttribute {()}

// details

all_basic_types:
  ty=signed_basic_types {()}
| ty=signable_types {()}
| ty=non_signable_types {()}

all_basic_types_without_braces:
  ty=signed_basic_types {()}
| ty=signable_types {()}
| ty=non_signable_types_without_braces {()}

all_basic_types_signable:
  ty=signed_basic_types_tyempty {()}
| ty=signable_types {()}
| p=type_ident_or_template {()}

all_basic_types_non_signable:
  ty=non_signable_types_no_ident {()}

// more details

signable_types_no_ident:
  ty=Tchar {()}
| ty=Tshort {()}
| ty1=Tshort ty2=Tint {()}
| ty=Tint {()}
| p=TMetaType {()}
| ty1=Tlong {()}
| ty1=Tlong ty2=Tint {()}
| ty1=Tlong ty2=Tlong {()}
| ty1=Tlong ty2=Tlong ty3=Tint {()}

signable_types:
  ty=signable_types_no_ident {()}
| r=TRuleName TDot p=TIdent {()}

non_signable_types_no_ident_with_braces:
    | s=Tenum k=option(enum_key) i=option(type_ident) base=ioption(enum_base) l=TOBrace ids=enum_decl_list r=TCBrace {()}
    | s=struct_or_union i=ioption(type_ident) l=TOBrace d=struct_decl_list r=TCBrace {()}
    | s=TMetaType l=TOBrace d=struct_decl_list r=TCBrace {()}

struct_or_union:
       s=Tstruct {()}
     | u=Tunion  {()}
     | c=Tclass  {()}

non_signable_types_no_ident_without_braces:
  ty=Tvoid {()}
| ty1=Tlong ty2=Tdouble {()}
| ty=Tdouble {()}
| ty=Tfloat {()}
| ty1=Tlong ty=Tdouble c=Tcomplex {()}
| ty=Tdouble c=Tcomplex {()}
| ty=Tfloat c=Tcomplex {()}
| ty=Tsize_t {()}
| ty=Tssize_t {()}
| ty=Tptrdiff_t {()}
| s=Tenum key=option(enum_key) i=type_ident {()}
| s=struct_or_union i=type_ident {()}
| s=Ttypename i=type_ident {()}
| Tdecimal TOPar enum_val TComma enum_val TCPar {()}
| Tdecimal TOPar enum_val TCPar {()}
| TTypeof TOPar eexpr TCPar {()}
| TTypeof TOPar ctype TCPar {()}
| TautoType {()}

non_signable_types_without_braces:
  ty=non_signable_types_no_ident_without_braces {()}
| p=type_ident_or_template {()}

non_signable_types:
  ty=non_signable_types_no_ident_without_braces {()}
| ty=non_signable_types_no_ident_with_braces {()}
| p=type_ident_or_template {()}

non_signable_types_no_ident:
  ty=non_signable_types_no_ident_without_braces {()}
| ty=non_signable_types_no_ident_with_braces {()}

signed_basic_types:
  r=Tsigned ty=signable_types {()}
| r=Tunsigned ty=signable_types {()}

signed_basic_types_tyempty:
  signed_basic_types {()}
| r=Tsigned {()}
| r=Tunsigned {()}

signed_or_unsigned:
| r=Tsigned {()}
| r=Tunsigned {()}

// typedef types

mctype:
| TMeta {()}
| ctype {()}

typedef_ctype:
  cv1=const_vol ty=all_basic_types cv2=const_vol_attr_list m=list(TMul) {()}
| lp=TOPar0 t=midzero_list(mctype,mctype) rp=TCPar0 {()}
| TMeta {()}

// enums

enum_decl_one:
    | disj_ident    {()}
    | disj_ident TEq enum_val {()}

enum_val:
   ident {()}
 | TInt {()}
 | lp=TOPar t=ctype rp=TCPar e=enum_val {()}
 | TMeta {()}
 | TEllipsis {()}
 | TMetaConst {()}
 | TMetaExp {()}
 | TMetaIdExp {()}

enum_decl_list:
   empty_list_start_if_cpp(enum_decl_one,edots_when(TEllipsis,enum_decl_one)) {()}

enum_key:
     Tstruct {()}
 |   Tclass {()}

enum_base:
     c=TDotDot t=ctype_without_braces {()}

// -----------------------------------------------------------------------------------
// STATEMENTS

statement:
  includes {()} /* shouldn't be allowed to be a single_statement... */
| TMeta {()}
| TMetaStm {()}
| option(expr) TPtVirg {()}
| TIf TOPar eexpr TCPar single_statement %prec TIf {()}
| TIf TOPar eexpr TCPar single_statement TElse single_statement {()}
| TFor TOPar option(eexpr) TPtVirg option(eexpr) TPtVirg option(eexpr) TCPar single_statement {()}
| TFor TOPar one_decl_var(TPtVirg) option(eexpr) TPtVirg option(eexpr) TCPar single_statement {()}
| TFor TOPar one_decl_var(TDotDot) initialize TCPar single_statement {()}
| TWhile TOPar eexpr TCPar single_statement {()}
| TWhile TOPar one_decl_noender TCPar single_statement {()}
| TDo single_statement TWhile TOPar eexpr TCPar TPtVirg {()}
| iter_ident TOPar eexpr_list_option TCPar single_statement {()}
| TSwitch TOPar eexpr TCPar TOBrace list(decl_var) list(case_line) TCBrace {()}
| TReturn eexpr TPtVirg {()}
| TReturn initialize_metalist_or_list(TOBrace) TPtVirg {()}
| TReturn TPtVirg {()}
| TBreak TPtVirg {()}
| TContinue TPtVirg {()}
| mident TDotDot {()}
| TGoto type_ident TPtVirg {()}
| TOBrace fun_start TCBrace {()}
| Texec TIdent exec_list TPtVirg {()}

single_statement:
  statement                         {()}
| s = close_boolean_statement(statement) {()}

close_boolean_statement(item):
  lp = TOPar0 t = midzero_list(item,item) rp = TCPar0 {()}
| lp = TOPar0 t = andzero_list(item,item) rp = TCPar0 {()}

case_line:
    TDefault TDotDot fun_start    {()}
  | TCase eexpr TDotDot fun_start {()}

// -----------------------------------------------------------------------------------
// INITIALIZER

initialize:
    eexpr {()}
  | initialize_meta_or_list {()}

initialize_meta_or_list:
  | TMetaInit {()}
  | initialize_metalist_or_list(TOBrace) {()}

initialize_metalist_or_list(lb):
  | lb initialize_list TCBrace {()}
  | TMetaInitList {()}

initialize2:
  /*arithexpr and not eexpr because can have ambiguity with comma*/
  /*dots and nests probably not allowed at top level, haven't looked into why*/
  arith_expr(eexpr,invalid) {()}
| nest_expressions_only     {()}
| initialize_meta_or_list   {()}
| nonempty_list(designator) TEq initialize2 {()}
| mident TDotDot initialize2 {()} /*in old kernel*/

designator:
 | TDot type_ident {()}
 | TOCro eexpr TCCro {()}
 | TOCro eexpr TEllipsis eexpr TCCro {()}

initialize_list:
   empty_list_start(initialize2,edots_when(TEllipsis,initialize)) {()}

// -----------------------------------------------------------------------------------
// DECLARATIONS

decl_statement:
    TMetaStmList {()}
  | decl_var     {()}
  | statement    {()}
  | TOPar0 t=midzero_list(fun_start,fun_start) TCPar0 {()}
  | TOPar0 t=andzero_list(fun_after_stm,fun_after_dots_or) TCPar0 {()}

/* a statement that is part of a list */
decl_statement_expr:
    TMetaStmList {()}
  | decl_var     {()}
  | statement    {()}
  | TOPar0 t=midzero_list(fun_after_stm,fun_after_dots_or) TCPar0 {()}
  | TOPar0 t=andzero_list(fun_after_stm,fun_after_dots_or) TCPar0 {()}

alignas: Talignas TOPar eexpr TCPar {()}

storage:
         s=Tstatic      {()}
       | s=Tauto        {()}
       | s=Tregister    {()}
       | s=Textern      {()}

decl: t=ctype d=direct_declarator(type_ident) endar=attr_list {()}
    | TAnIdent t=fullident cv2=const_vol_attr_list m=list(mul) d=direct_declarator(type_ident) endar=attr_list{()}
    | t=ctype {()}
    | TMetaParam {()}
    | TMeta {()}

decl_var:
    t=ctype pv=TPtVirg {()}
  | TMetaDecl {()}
  | al=ioption(alignas) s=ioption(storage) t=ctype
      d=comma_list_attr(direct_declarator(type_ident)) pv=TPtVirg {()}
  | f=funproto {()}
  | al=ioption(alignas) s=ioption(storage) t=ctype d=direct_declarator(type_ident)
      endattrs=attr_list q=TEq e=initialize pv=TPtVirg {()}
  /* type is a typedef name */
  | al=ioption(alignas) s=ioption(storage) cv=const_vol TATypeName i=fullident
      midattrs=const_vol_attr_list d=comma_list(d_ident) pv=TPtVirg {()}
  | al=ioption(alignas) s=ioption(storage) cv=const_vol TATypeName i=fullident
      midattrs=const_vol_attr_list d=d_ident endattrs=attr_list q=TEq e=initialize pv=TPtVirg {()}
  | s=ioption(storage) prear=attr_list d=decl_ident
      o=TOPar e=eexpr_list_option c=TCPar ar=attr_list p=TPtVirg {()}
  | s=ioption(storage) prear=attr_list
      d=decl_ident o=TOPar e=eexpr_list_option c=TCPar ar=attr_list q=TEq i=initialize p=TPtVirg {()}
  | s=Ttypedef t=typedef_ctype d=comma_list(direct_declarator(typedef_ident)) pv=TPtVirg {()}

no_decl_var(ender):
    t=ctype pv=ender {()}
  | TMetaDecl {()}
  | one_decl_noender ender {()}

%inline
one_decl_var(ender):
  | TMetaDecl {()}
  | f=funproto {()}
  | one_decl_noender ender {()}

one_decl_noender:
  | al=ioption(alignas) s=ioption(storage) t=ctype d=direct_declarator(type_ident)
      endattrs=attr_list {()}
  | al=ioption(alignas) s=ioption(storage) t=ctype d=direct_declarator(type_ident)
      endattrs=attr_list q=TEq e=initialize {()}
  /* type is a typedef name */
  | al=ioption(alignas) s=ioption(storage) cv=const_vol TATypeName i=fullident midattrs=const_vol_attr_list
      d=d_ident endattrs=attr_list {()}
  | al=ioption(alignas) s=ioption(storage) cv=const_vol TATypeName i=fullident midattrs=const_vol_attr_list
      d=d_ident a=attr_list q=TEq e=initialize {()}
  | s=ioption(storage) par=attr_list d=decl_ident o=TOPar e=eexpr_list_option c=TCPar ar=attr_list {()}
  | s=ioption(storage) par=attr_list
      d=decl_ident o=TOPar e=eexpr_list_option c=TCPar ar=attr_list q=TEq i=initialize {()}

direct_declarator(ident_type):
    ident_type {()}
  | o=TOPar m=list(TMul) d=direct_declarator(ident_type) c=TCPar {()}
  | d=direct_declarator(ident_type) a=array_dec {()}
  | d=direct_declarator(ident_type) o=TOPar arglist=decl_list(name_opt_decl) c=TCPar {()}

array_dec: l=TOCro i=option(eexpr) r=TCCro {()}

name_opt_decl:
      decl  {()}

d_ident:
  type_ident list(array_dec) {()}

%inline
const_vol:
  /* empty */  {()}
| Tconst       {()}
| Tvolatile    {()}
| Tconst Tvolatile    {()}
| Tvolatile Tconst    {()}

// struct

struct_decl:
      TNothing        {()}
    | struct_decl_one {()}

struct_decl_list:
   struct_decl_list_start {()}

struct_decl_list_start:
  /* empty */                        {()}
| struct_decl struct_decl_list_start {()}
| d=edots_when(TEllipsis,struct_decl_one) {()}
| d=edots_when(TEllipsis,struct_decl_one) s=struct_decl r=struct_decl_list_start {()}

struct_decl_one:
    | TMetaField {()}
    | TMetaFieldList {()}
    | TMeta {()}
    | lp=TOPar0 t=midzero_list(struct_decl_one,struct_decl_one) rp=TCPar0 {()}
    | lp=TOPar0 t=andzero_list(struct_decl_one,struct_decl_one) rp=TCPar0 {()}
    | d=decl_ident o=TOPar e=eexpr_list_option c=TCPar ar=attr_list p=TPtVirg {()}
    | directive {()}
    | t=ctype_only_signable d=direct_decl_option(type_ident) bf=struct_bitfield? pv=TPtVirg {()}
    | t=ctype_only_non_signable d=direct_decl_option(type_ident) pv=TPtVirg {()}
    | fas=TPrivate dd=TDotDot {()}
    | fas=TProtected dd=TDotDot {()}
    | fas=TPublic dd=TDotDot {()}
    | cv=const_vol_attr_list TAnIdent tid=fullident d=direct_decl_option(type_ident) bf=struct_bitfield? pv=TPtVirg {()}

direct_decl_option(ident_type):
    {()}
  | d=direct_declarator(ident_type) endar=attr_list {()}

struct_bitfield:
   c=TDotDot e=expr {()}

// -----------------------------------------------------------------------------------
// EXPRESSIONS

expr:  pre_basic_expr(expr,invalid) {()}
/* allows ... and nests */
eexpr: pre_basic_expr(eexpr,dot_expressions) {()}
/* allows nests but not .... */
dexpr: pre_basic_expr(eexpr,nest_expressions) {()}
dargexpr: basic_expr(eexpr,nest_expressions) {()} /* no sequences */

invalid:
  TInvalid {()}

dot_expressions:
  TEllipsis {()}
| nest_expressions {()}

/* not clear what whencode would mean, so just drop it */
nest_expressions:
  TOEllipsis e=expr_dots(TEllipsis) c=TCEllipsis {()}
| TPOEllipsis e=expr_dots(TEllipsis) c=TPCEllipsis {()}
| TMeta {()}

nest_expressions_only:
  TOEllipsis e=expr_dots(TEllipsis) c=TCEllipsis {()}
| TPOEllipsis e=expr_dots(TEllipsis) c=TPCEllipsis {()}

//whenexp: TWhen TNotEq w=eexpr TLineEnd {()}

pre_basic_expr(recurser,primary_extra):
   basic_expr(recurser,primary_extra)                     {()}
 | pre_basic_expr(recurser,primary_extra) TComma
     basic_expr(recurser,primary_extra)
     {()}

basic_expr(recurser,primary_extra):
   assign_expr(recurser,primary_extra)                     {()}

assign_expr(r,pe):
    cond_expr(r,pe)                        {()}
  | unary_expr(r,pe) TOpAssign assignable_expression {()}
  | unary_expr(r,pe) TEq assignable_expression {()}
  | unary_expr(r,pe) TMetaAssignOp assignable_expression {()}

assignable_expression:
    initialize_metalist_or_list(TOBrace) {()}
  | assign_expr_bis {()}

assign_expr_bis:
    cond_expr(eexpr,dot_expressions)                        {()}
  | unary_expr(eexpr,dot_expressions) TOpAssign assign_expr_bis {()}
  | unary_expr(eexpr,dot_expressions) TEq assign_expr_bis {()}

cond_expr(r,pe):
    arith_expr(r,pe)                         {()}
  | l=arith_expr(r,pe) w=TWhy t=option(eexpr) dd=TDotDot r=cond_expr(r, pe) {()}
  | cppnew                                   {()}

arith_expr(r,pe):
    cast_expr(r,pe)                         {()}
  | arith_expr(r,pe) TMul    arith_expr_bis {()}
  | arith_expr(r,pe) TDmOp   arith_expr_bis {()}
  | arith_expr(r,pe) TPlus   arith_expr_bis {()}
  | arith_expr(r,pe) TMinus  arith_expr_bis {()}
  | arith_expr(r,pe) TShLOp  arith_expr_bis {()}
  | arith_expr(r,pe) TShROp  arith_expr_bis {()}
  | arith_expr(r,pe) TLogOp  arith_expr_bis {()}
  | arith_expr(r,pe) TEqEq   arith_expr_bis {()}
  | arith_expr(r,pe) TNotEq  arith_expr_bis {()}
  | arith_expr(r,pe) TAnd    arith_expr_bis {()}
  | arith_expr(r,pe) TOr     arith_expr_bis {()}
  | arith_expr(r,pe) TXor    arith_expr_bis {()}
  | arith_expr(r,pe) TAndLog arith_expr_bis {()}
  | arith_expr(r,pe) TOrLog  arith_expr_bis {()}
  | arith_expr(r,pe) TMetaBinaryOp  arith_expr_bis {()}

// allows dots now that an expression-specific token has been seen
// need an extra rule because of recursion restrictions
arith_expr_bis:
    cast_expr(eexpr,dot_expressions)                         {()}
  | arith_expr_bis TMul    arith_expr_bis {()}
  | arith_expr_bis TDmOp    arith_expr_bis {()}
  | arith_expr_bis TPlus   arith_expr_bis {()}
  | arith_expr_bis TMinus  arith_expr_bis {()}
  | arith_expr_bis TShLOp    arith_expr_bis {()}
  | arith_expr_bis TShROp    arith_expr_bis {()}
  | arith_expr_bis TLogOp    arith_expr_bis {()}
  | arith_expr_bis TEqEq   arith_expr_bis {()}
  | arith_expr_bis TNotEq  arith_expr_bis {()}
  | arith_expr_bis TAnd    arith_expr_bis {()}
  | arith_expr_bis TOr     arith_expr_bis {()}
  | arith_expr_bis TXor    arith_expr_bis {()}
  | arith_expr_bis TAndLog arith_expr_bis {()}
// no OrLog because it is left associative and this is for
// a right argument, not sure why not the same problem for AndLog

cast_expr(r,pe):
    unary_expr(r,pe)                      {()}
  | lp=TOPar t=ctype rp=TCPar e=cast_expr(r,pe) {()}
  | lp=TOPar t=ctype d=direct_abstract_d rp=TCPar e=cast_expr(r,pe) {()}

direct_abstract_d:
    o=TOPar m=list(mul) d=direct_abstract_d c=TCPar {()}
  | a=array_dec {()}
  | d=direct_abstract_d a=array_dec {()}
  | o=TOPar arglist=decl_list(name_opt_decl) c=TCPar {()}
  | d=direct_abstract_d o=TOPar arglist=decl_list(name_opt_decl) c=TCPar {()}

unary_expr(r,pe):
    postfix_expr(r,pe)                   {()}
  | TInc unary_expr_bis {()}
  | TDec unary_expr_bis {()}
  | unary_op cast_expr(r,pe) {()}
  | TSizeof unary_expr_bis {()}
  | s=TSizeof lp=TOPar t=ctype rp=TCPar {()}
  | Tdelete unary_expr_bis {()}
  | s=Tdelete lb=TOCro rb=TCCro exp=unary_expr_bis {()}

cppnew:
  (* There are a total of 8 variations of New, because of three independant binary possibilities,
   that is, new (placement params)|None (type)|type initilizer|None *)
    n=TNew lp1=TOPar t=ctype rp1=TCPar args=cpp_initialiser  {()}
  | n=TNew t=ctype_without_braces args=cpp_initialiser {()}
  | n=TNew pp=placement_params t=ctype_without_braces {()}

  | n=TNew lp1=TOPar t=ctype rp1=TCPar {()}
  | n=TNew t=ctype_without_braces {()}
  | n=TNew pp=placement_params lp2=TOPar t=ctype rp2=TCPar {()}
  | n=TNew pp=placement_params lp2=TOPar t=ctype rp2=TCPar args=cpp_initialiser {()}
  | n=TNew pp=placement_params t=ctype_without_braces args=cpp_initialiser {()}

cpp_initialiser:
      lp=TOPar args=eexpr_list_option rp=TCPar {()}
  |   lb=TOBrace args=eexpr_list_option rb=TCBrace {()}

placement_params:
      lp=TOPar args=eexpr_list_option_without_ctype rp=TCPar {()}

// version that allows dots
unary_expr_bis:
    postfix_expr(eexpr,dot_expressions)                   {()}
  | TInc unary_expr_bis {()}
  | TDec unary_expr_bis {()}
  | unary_op cast_expr(eexpr,dot_expressions) {()}
  | TSizeof unary_expr_bis {()}
  | s=TSizeof lp=TOPar t=ctype rp=TCPar {()}
  | Tdelete unary_expr_bis {()}
  | s=Tdelete lb=TOCro rb=TCCro t=unary_expr_bis {()}

/*  | n=TNew lp1=TOPar t=ctype rp1=TCPar args=cpp_initialiser {()}
  | n=TNew t=ctype_without_braces args=cpp_initialiser {()}
  | n=TNew pp=placement_params lp2=TOPar t=ctype rp2=TCPar args=cpp_initialiser {()}
  | n=TNew pp=placement_params t=ctype_without_braces args=cpp_initialiser {()}


  | n=TNew lp1=TOPar t=ctype rp1=TCPar {()}
  | n=TNew t=ctype_without_braces {()}
  | n=TNew pp=placement_params lp2=TOPar t=ctype rp2=TCPar {()}
  | n=TNew pp=placement_params t=ctype_without_braces {()}
*/
unary_op: TAnd    {()}
	| TMul    {()}
	| TPlus   {()}
	| TMinus  {()}
	| TTilde  {()}
	| TBang   {()}

postfix_expr(r,pe):
   qual_expr(r,pe)                            {()}
 | postfix_expr(r,pe) TOCro eexpr_list TCCro {()}
 | postfix_expr(r,pe) TDot   type_ident {()}
 | postfix_expr(r,pe) TPtrOp type_ident {()}
 | postfix_expr(r,pe) TInc {()}
 | postfix_expr(r,pe) TDec {()}
 | postfix_expr(r,pe) TOPar eexpr_list_option TCPar {()}
 /*(* gccext: also called compound literals *)
   empty case causes conflicts */
 | TOPar ctype TCPar initialize_metalist_or_list(TOBrace) {()}

qual_expr(r,pe):
   primary_expr(r,pe)          {()}

primary_expr(recurser,primary_extra):
   func_ident   {()}
 | func_ident TInf3 eexpr_list TSup3 {()}
 | TAndLog ident {()}
 | TInt {()}
 | TFloat {()}
 | TString {()}
 | TChar {()}
 | TDecimalCst {()}
 | TMetaConst {()}
 | TMetaErr {()}
 | TMetaExp {()}
 | TMetaIdExp {()}
 | TMetaLocalIdExp {()}
 | TMetaGlobalIdExp {()}
 | TOPar eexpr TCPar {()}
 | TOPar0 midzero_list(recurser,eexpr) TCPar0 {()}
 | TOPar0 andzero_list(recurser,eexpr) TCPar0 {()}
 | primary_extra {()}

expr_dots(dotter):
    r=no_dot_start_end(dexpr,edots_when(dotter,eexpr)) {()}

edots_when(dotter,when_grammar):
    d=dotter                                      {()}
  | d=dotter t=TWhen e=TNotEq w=when_grammar TLineEnd {()}

// used in NEST
no_dot_start_end(grammar,dotter):
  g=grammar dg=list(pair(dotter,grammar)) {()}


// -----------------------------------------------------------------------------------
// ARGUMENTS

/* arg expr.  may contain a type or a explist metavariable */
aexpr:
    aexpr_without_ctype                                 {()}
  | ctype {()}

aexpr_or_list:
    aexpr {()}
  | initialize_metalist_or_list(TOBrace) {()}

aexpr_without_ctype:
    dargexpr {()}
  | TMetaExpList {()}

eexpr_list_option:
    empty_list_start(aexpr_or_list,TEllipsis) {()}

eexpr_list:
    nonempty_list_start(aexpr,TEllipsis) {()}

eexpr_list_option_without_ctype:
    empty_list_start(aexpr_without_ctype,TEllipsis) {()}

arg_list(arg):
  arglist=separated_llist(TComma, argorellipsis(one_arg(arg))) {()}

argorellipsis(arg):
  arg=arg {()}
| x=TVAEllipsis {()}
| y=TEllipsis {()}

one_arg(arg):
  arg=arg  {()}
| metaparamlist=TMetaParamList {()}

/* Lists of arguments in template declarations */

template_argorellipsis(arg):
  arg=arg {()}
| y=TEllipsis {()}

// -----------------------------------------------------------------------------------
// IDENTIFIERS

fullident:
       pure_ident {()}
     | fullident TColonColon type_ident {()}
     | TColonColon type_ident {()}
     | fullident TTemplateStart eexpr_list TTemplateEnd {()}
     | wrapped_sym_ident {()}
     | TMetaId {()}

ident: pure_ident {()}
     | wrapped_sym_ident {()}
     | TMetaId {()}

wrapped_sym_ident:
  TSymId {()}

pure_ident:
    TIdent {()}

mident: TMeta {()}
      | ident {()}

mfullident: TMeta {()}
      | fullident {()}

disj_ident:
       mident {()}
     | s = close_disj_ident(disj_ident) {()}

disj_fullident:
       mfullident {()}
     | s = close_disj_ident(disj_fullident) {()}

close_disj_ident(sub_ident):
     | lp=TOPar0 t=midzero_list(sub_ident,sub_ident) rp=TCPar0 {()}
     | lp=TOPar0 t=andzero_list(sub_ident,sub_ident) rp=TCPar0 {()}

func_ident:
       TAnIdent fullident {()}
     | metafunc {()}

fn_ident: disj_fullident {()}
     | metafunc {()}

metafunc:
     | TMetaFunc      {()}
     | TMetaLocalFunc {()}

decl_ident:
       TDeclarerId   {()}
     | TMetaDeclarer {()}
     | s = close_disj_ident(decl_ident) {()}

iter_ident:
       TIteratorId   {()}
     | TMetaIterator {()}

typedef_ident:
       ident {()}
     | TMeta {()}
     | TMetaType {()}

type_ident: disj_ident {()}
     | TATypeName fullident {()}

type_ident_or_template:
     | TATypeName fullident {()}

// -----------------------------------------------------------------------------------
// EXEC

// IBM C only
exec_list:
    /* empty */ {()}
  | TDotDot exec_front_ident exec_ident exec_list {()}
  | TIdent exec_ident2 exec_list {()}
  | TEllipsis exec_list {()}

exec_front_ident:
    ident {()}
  | TMetaIdExp {()}
  | TMetaExp {()}

exec_ident: {()}
 | TDot   type_ident exec_ident {()}
 | TPtrOp type_ident exec_ident {()}

exec_ident2: {()}
 | TDot   TIdent exec_ident2 {()}
 | TPtrOp TIdent exec_ident2 {()}

// -----------------------------------------------------------------------------------
// DIRECTIVES

includes:
| TUndef TLineEnd {()}
| d=defineop TLineEnd {()}
| d=defineop t=ctype TLineEnd {()}
| defineop b=toplevel_seq_start(toplevel_after_dots) TLineEnd {()}
| directive {()}

defineop:
  TDefine {()}
| TDefineParam define_param_list_option TCPar { () }

define_param_list_option:
    empty_list_start(dparam,TEllipsis) {()}

dparam: mident {()}
| TMetaDParamList {()}
| mident TVAEllipsis {()}
| TVAEllipsis {()}

directive:
  TIncludeL {()}
| TIncludeNL {()}
| TIncludeAny {()}
| TInclude TMetaExp {()}
| TPragma TLineEnd {()}
| TUsing TNamespace TAnIdent fullident TPtVirg {()}
| TUsing TAnIdent fullident TEq ctype TPtVirg {()}
| TUsing TAnIdent fullident TPtVirg {()}

// -----------------------------------------------------------------------------------
// COMBINATORS

%inline comma_list(elem):
  l=separated_nonempty_list(TComma,elem) {()}

comma_list_attr(elem):
    elem ar=attr_list {()}
  | elem TComma comma_list_attr(elem) {()}

midzero_list(elem,aft):
  a=elem b=list(mzl(aft)) {()}

mzl(elem):
  a=TMid0 b=elem {()}

andzero_list(elem,aft):
  a=elem b=nonempty_list(azl(aft)) {()}

azl(elem):
  a=TAnd0 b=elem {()}

empty_list_start(elem,dotter):
  /* empty */ {()}
| list=nonempty_list_start(elem,dotter) {()}

empty_list_start_if_cpp(elem,dotter):
    /* empty */
  {()}
| list=nonempty_list_start(elem,dotter) {()}

nonempty_list_start(elem,dotter): /* dots allowed */
  element=elem {()}
| element=elem comma=TComma {()}
| element=elem comma=TComma remainder=nonempty_list_start(elem,dotter) {()}
| TNothing list=nonempty_list_start(elem,dotter) {()}
| dotter=dotter {()}
| dotter=dotter comma=TComma {()}
| dotter=dotter comma=TComma remainder=continue_list(elem,dotter) {()}

continue_list(elem,dotter): /* dots not allowed */
  element=elem {()}
| element=elem comma=TComma {()}
| element=elem comma=TComma remainder=nonempty_list_start(elem,dotter) {()}
| TNothing list=nonempty_list_start(elem,dotter) {()}

%inline separated_llist(separator, X):
  xs = reverse_separated_llist(separator, X) {()}

%inline reverse_separated_llist(separator, X):
    {()}
| xs = reverse_separated_nonempty_llist(separator, X) {()}

reverse_separated_nonempty_llist(separator, X):
  x = X {()}
| xs = reverse_separated_nonempty_llist(separator, X); s=separator; x = X {()}
| xs = reverse_separated_nonempty_llist(separator, X); s=separator; TNothing; x = X {()}
