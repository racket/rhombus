#lang rhombus/scribble/manual
@(import:
    "common.rhm" open
    "nonterminal.rhm" open
    "macro.rhm")

@title{Map Configurations}

@doc(
  space.transform key_comp
){

 The @tech{space} for bindings of identifiers and operators that can
 be used as @tech{map configurations}.

}

@doc(
  ~meta
  def key_comp_meta.space :: SpaceMeta
){

 A compile-time value that identifies the same space as
 @rhombus(key_comp, ~space). See also @rhombus(SpaceMeta, ~annot).

@(history:
    ~added "1.1.0.4")

}


@doc(
  ~nonterminal:
    equals_func_expr: block expr
    hash_code_func_expr: block expr

  defn.macro '«key_comp.def '$id_or_op_name':
                 $ref_by_clause
                 ...
                 »'
  grammar ref_by_clause
  | ~equals: $equals_func_expr
  | ~hash_code: $hash_code_func_expr
){

 Defines @rhombus(id_or_op_name) as a @deftech{map configuration} like
 @rhombus(===, ~key_comp) and for use with forms like @rhombus(Map.by)
 and @rhombus(Set.by).

 The result of @rhombus(equals_func_expr) should be a function that
 takes three arguments: two values to compare, and a function to use for
 recursive comparison.

 The result of @rhombus(hash_code_func_expr) should be a function that
 takes two arguments: the value to hash, and a function to use for
 recursive hashing.

}
