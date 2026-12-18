#lang rhombus/scribble/manual
@(import:
    "common.rhm" open
    "nonterminal.rhm" open
    "macro.rhm"
    meta_label:
      rhombus/syntax_map open)

@(def statinfo_key_defn = @rhombus(statinfo.key, ~defn))

@title{Static Information}

@doc(
  space.transform statinfo
){

 The @tech{space} for bindings of identifiers that provide static
 information.

}

@doc(
  ~meta
  def statinfo_meta.space :: SpaceMeta
){

 A compile-time value that identifies the same space as
 @rhombus(statinfo, ~space). See also @rhombus(SpaceMeta, ~annot).

@(history:
    ~added "1.1.0.4")

}


@doc(
  defn.macro '«statinfo.macro '$id':
                 $body
                 ...»'
){

 Binds @rhombus(id) in the static-information space to
 associate the static information produced by the @rhombus(body) block.
 This static information applies to a use of @rhombus(id) in the
 expression space. The static information produced by the
 @rhombus(body) block must be in unpacked form (i.e.,
 @rhombus(statinfo_meta.pack) is applied automatically). The
 @rhombus(id) is bound in the @rhombus(statinfo, ~space)
 @tech{space}.

 See @secref(~doc: model_doc, "annotation-macro") for an example.

}

@doc(
  ~meta
  fun statinfo_meta.wrap(expr_stx:: Syntax,
                         statinfo_stx :: Syntax)
    :: Syntax
){

 Returns a syntax object for an expression equivalent to
 @rhombus(expr_stx), but with the static information
 @rhombus(statinfo_stx) attached. The @rhombus(statinfo_stx)
 information must be in unpacked form (i.e.,
 @rhombus(statinfo_meta.pack) is applied automatically).

 See @secref(~doc: model_doc, "annotation-macro") for an example.

}

@doc(
  ~meta
  fun statinfo_meta.pack(statinfo_stx :: Syntax) :: Syntax
){

 Converts static information described by @rhombus(statinfo_stx) into
 an opaque internal format. The given @rhombus(statinfo_stx) must
 match the form

@rhombusblock(
   ((#,(@rhombus(key_id, ~var)), #,(@rhombus(val, ~var))), ...))

 Keys for static information are compared based on binding, not merely
 the key's symbolic form. Key identifiers should be defined with
 @rhombus(statinfo.key, ~defn).

 See @secref(~doc: model_doc, "annotation-macro") for an example.

}

@doc(
  ~meta
  fun statinfo_meta.unpack(statinfo_stx :: Syntax) :: Syntax
){

 The inverse of @rhombus(statinfo_meta.pack). This function is
 potentially useful to parse a result from
 @rhombus(statinfo_meta.lookup) for a key whose value is packed
 static information.

}

@doc(
  ~meta
  fun statinfo_meta.pack_group(statinfo_stx :: Syntax)
    :: Syntax
  fun statinfo_meta.unpack_group(statinfo_stx :: Syntax)
    :: Syntax
){

 Analogous to @rhombus(statinfo_meta.pack) and
 @rhombus(statinfo_meta.unpack), but for a sequence of static information
 sets, such as one set of static information per value produced by a
 multiple-value expression (see @rhombus(statinfo_meta.values_key)).

 An unpacked sequence is represented as a group syntax object, where
 each term in the group is unpacked static information in the sense of
 @rhombus(statinfo_meta.pack).

}

@doc(
  ~meta
  fun statinfo_meta.check_function_arity(arity :: Syntax,
                                         num_args :: Nat,
                                         arg_kws :: List.of(Keyword))
    :: Boolean
){

 Takes packed arity information associated with
 @rhombus(statinfo_meta.function_arity_key), the number of non-keyword
 arguments in a function call, and a list of keywords for keyword
 arguments in a function call, and reports whether the arguments are
 consist with the packed arity information---that is, that the number and
 keyword arguments will be accepted.

}

@doc(
  ~meta
  fun statinfo_meta.pack_call_result([[arity_mask :: Int,
                                       statinfo_stx :: Syntax],
                                      ...])
    :: Syntax
  fun statinfo_meta.unpack_call_result(call_stx :: Syntax)
    :: [[Int, Syntax], ...]
){

 Analogous to @rhombus(statinfo_meta.pack) and
 @rhombus(statinfo_meta.unpack), but for information that represents
 function-call results, where a result may be specific to different
 numbers of arguments. Information of this shape is used with
 @rhombus(statinfo_meta.call_result_key). See also
 @rhombus(statinfo_meta.unpack_call_result_for).

 Each @rhombus(arity_mask) has a bit set for each number of arguments
 where the associated @rhombus(statinfo_stx) describes the function
 result. For example, a @tech(~doc: guide_doc){property} or @tech(~doc: ref_doc){context parameter}
 function may have a result that depends on the number of argument it
 receives. A mask of @rhombus(-1) indicates a result that applies for any
 number of arguments. Each @rhombus(statinfo_stx) represents static
 information for the result in unpacked form.

 Result static information can also depend on the static information
 associated to actual argument expressions at a call site. A
 @rhombus(statinfo_meta.dependent_result_key) mapping can be included
 in a @rhombus(statinfo_stx) to implement that dependency, where the
 value is packed by @rhombus(statinfo_meta.pack_dependent_result).
}

@doc(
  ~meta
  fun statinfo_meta.unpack_call_result_for(
    call_stx :: Syntax,
    args :: annot_meta.Dependencies
  ) :: Syntax
){

 Similar to @rhombus(statinfo_meta.unpack_call_result), but further
 processes the result based on the argument description in
 @rhombus(args). The number of by-position arguments and the keyword
 arguments described in @rhombus(args) determine the arity-specific
 result that is used, and a @rhombus(statinfo_meta.dependent_result_key)
 mapping is further resolved to compute dependent static information.
 The result is unpacked static information.

@(history:
    ~added "1.0.0.1")

}

@doc(
  ~meta
  fun statinfo_meta.pack_dependent_result(
    bridge_name :: Identifier,
    data :: Syntax,
    env :: Map.of(Identifier, Any) = {}
  ) :: Syntax
  fun statinfo_meta.unpack_dependent_result(dep_stx :: Syntax)
    :: values(Identifier,
              Syntax,
              Map.by(equal_name_and_scopes).of(Identifier, Any))
){

 Analogous to @rhombus(statinfo_meta.pack) and
 @rhombus(statinfo_meta.unpack), but for information that represents a
 dependent function-call result within static information packed by
 @rhombus(statinfo_meta.call_result_key).

 The @rhombus(bridge_name) identifier should be defined as a function
 that accepts two arguments: the @rhombus(data) syntax object and a
 @rhombus(annot_meta.Dependencies) object. The result should be static
 information in packed form to use for the function-call result.

 The @rhombus(env) argument describes a closure over dependent variables
 that is captured or should be captured when the result is selected for a
 function call. Captured information is represented by a map whose values
 are syntax objects for packed static information. Capturing instructions
 are represented by a map who values are each an integer, keyword, or
 identifier, indicating a by-position argument, keyword argument, or
 surrounding-closure captured variable whose information should be
 captured.

 Typically, @rhombus(data) includes position information derived from
 @rhombus(annot_meta.Context) in an annotation macro, and then static
 information is found within @rhombus(annot_meta.Dependencies) using the
 recorded position.

}

@doc(
  ~meta
  fun statinfo_meta.pack_index_result(
    default_statinfo_stx :: maybe(Syntax),
    [[key :: Any, statinfo_stx :: Syntax],
     ...]
  ) :: Syntax
  fun statinfo_meta.unpack_index_result(
    index_stx :: Syntax
  ) :: values(maybe(Syntax), [[Any, Syntax], ...])
  fun statinfo_meta.unpack_uniform_index_result(
    index_stx :: Syntax
  ) :: Syntax
  fun statinfo_meta.unpack_index_result_at_index(
    index_stx :: Syntax,
    key :: Any
  ) :: Syntax
){

 Analogous to @rhombus(statinfo_meta.pack) and
 @rhombus(statinfo_meta.unpack), but for information that represents an
 indexing result via @rhombus([]) (i.e., @rhombus(#%index)).

 In the simple case, the static information for indexing is packed
 static information (in the sense of @rhombus(statinfo_meta.pack)) that
 applies to all indices. In the more general case, a specific indexing
 key can have specific packed information. The
 @rhombus(statinfo_meta.pack_index_result) and
 @rhombus(statinfo_meta.unpack_index_result) functions work on that
 general form. The @rhombus(default_statinfo_stx) information applies to
 any key that is not among the specifically listed @rhombus(key)s. If
 @rhombus(default_statinfo_stx) is @rhombus(#false), the implication is
 that only keys listed as @rhombus(key)s are available.

 For an unknown index, the right static information is not just
 @rhombus(default_statinfo_stx), but that information combined via
 @rhombus(statinfo_meta.or) with all @rhombus(key)-specific
 @rhombus(statinfo_stx)s. The
 @rhombus(statinfo_meta.unpack_uniform_index_result) convenience function
 performs that combination, while the
 @rhombus(statinfo_meta.unpack_index_result_at_index) convenience
 function extracts a key-specific value, if available, or uses
 @rhombus(default_statinfo_stx) otherwise.

}

@doc(
  ~meta
  fun statinfo_meta.lookup(expr_stx :: Syntax,
                           key :: Identifier)
    :: maybe(Syntax)
){

 Finds static information for @rhombus(expr_stx), which might be a
 name with static information associated to its binding, or it might be an
 expression with static information associated directly. The result is
 a syntax object for the value associated to @rhombus(key) in that
 static information, or @rhombus(#false) if no information or value
 for @rhombus(key) is available.

 Keys for static information are compared based on binding, not merely
 the key's symbolic form.  Key identifiers should be defined with
 @statinfo_key_defn.

}

@doc(
  ~meta
  fun statinfo_meta.gather(expr_stx :: Syntax)
    :: Syntax
  fun statinfo_meta.replace(expr_stx :: Syntax,
                            statinfo_stx :: Syntax)
    :: Syntax
){

 Returns or replaces all of the static information of @rhombus(expr_stx)
 in unpacked form. The result of @rhombus(statinfo_meta.gather) can be
 used with @rhombus(statinfo_meta.find) to get the same values as using
 @rhombus(statinfo_meta.lookup) on @rhombus(expr_stx). The result of
 @rhombus(statinfo_meta.replace) is the same expression as
 @rhombus(expr_stx), but removing any static information that is directly
 attached to @rhombus(expr_stx) and replacing it with
 @rhombus(statinfo_stx).

}

@doc(
  ~meta
  fun statinfo_meta.find(statinfo_stx :: Syntax,
                         key :: Identifier)
    :: maybe(Syntax)
){

 Searches for @rhombus(key) in @rhombus(statinfo_stx), returning a
 syntax-object value if the key is found, @rhombus(#false) otherwise.

}

@doc(
  ~meta
  fun statinfo_meta.and(statinfo_stx :: Syntax, ...) :: Syntax
  fun statinfo_meta.or(statinfo_stx :: Syntax, ...) :: Syntax
){

 Takes static information in unpacked form and combines it into one set
 of static information in unpacked form, where the returned information
 is the ``and'' or ``or'' of all given information.

 An ``and'' combination corresponds to the @rhombus(&&, ~annot)
 annotation operator. From the perspective of static-information keys and
 values, it's like a union: any key that is in a @rhombus(statinfo_stx)
 argument is included in the result, and if multiple
 @rhombus(statinfo_stx) arguments have the key, the values associated
 with those keys will be ``and''ed. That combination is true even if
 one of the @rhombus(statinfo_stx) arguments has the static information of
 @rhombus(Never, ~annot) as represented by @rhombus(statinfo_meta.never_key).

 An ``or'' combination corresponds to the @rhombus(||, ~annot) annotation
 operator. From the perspective of static-information keys and values,
 it's like an intersection: only a key that is in all
 @rhombus(statinfo_stx) arguments is included in the result, and the
 value in each @rhombus(statinfo_stx) is ``or''ed for the result.
 However, if a @rhombus(statinfo_stx) argument has the static information of
 @rhombus(Never, ~annot), that @rhombus(statinfo_stx) is effectively discarded.
 If no @rhombus(statinfo_stx) arguments are provided to @rhombus(statinfo_meta.or),
 the result is the same static information as for @rhombus(Never, ~annot).

}


@doc(
  ~nonterminal:
    and_func_expr: block expr
    or_func_expr: block expr

  defn.macro '«statinfo.key $id:
                 $clause
                 ...»'
  grammar clause
  | ~and: $and_func_expr
  | ~or: $or_func_expr
){

 Binds @rhombus(id) for use as a static info key identifier. Both
 @rhombus(and_func_expr) and @rhombus(or_func_expr) are
 required, and they should each produce a function that accepts two
 syntax objects as values for static information keyed by @rhombus('id').
 The @rhombus(~and) function is used, for example, on static information from
 annotations combined with @rhombus(&&, ~annot), and the @rhombus(~or) function is used
 on static information from annotations combined with
 @rhombus(||, ~annot).

 Typically, a definition @rhombus(statinfo.key id) should be paired with
 a definition @rhombus(meta #,(rhombus(def)) #,(rhombus(id_key, ~var)) = 'id') so
 that @rhombus(id_key, ~var) can be used directly as a key, instead of
 @rhombus('id').

 When a static information key is not an identifier bound via
 @rhombus(statinfo.key, ~defn), then default @rhombus(~and) and @rhombus(~or) functions
 are used for the key's values. The default functions use the same merge
 operations as @rhombus(statinfo_meta.call_result_key), which means that
 they merge nested static information.

}


@doc(
  ~meta
  def statinfo_meta.function_arity_key :: Identifier
  def statinfo_meta.call_result_key :: Identifier
  def statinfo_meta.dependent_result_key :: Identifier
  def statinfo_meta.index_result_key :: Identifier
  def statinfo_meta.index_get_key :: Identifier
  def statinfo_meta.index_set_key :: Identifier
  def statinfo_meta.append_key :: Identifier
  def statinfo_meta.contains_key :: Identifier
  def statinfo_meta.dot_provider_key :: Identifier
  def statinfo_meta.sequence_constructor_key :: Identifier
  def statinfo_meta.sequence_element_key :: Identifier
  def statinfo_meta.list_bounds_key :: Identifier
  def statinfo_meta.pairlist_bounds_key :: Identifier
  def statinfo_meta.maybe_key :: Identifier
  def statinfo_meta.flonum_key :: Identifier
  def statinfo_meta.fixnum_key :: Identifier
  def statinfo_meta.values_key :: Identifier
  def statinfo_meta.indirect_key :: Identifier
  def statinfo_meta.never_key :: Identifier
){

 Values that can be used to associate static information with an
 expression:

 @itemlist(

  @item{@rhombus(statinfo_meta.function_arity_key): Packed information
        about the number of arguments and keywords that are accepted if
        the result value if the expression is called as a function;
        see @rhombus(statinfo_meta.check_function_arity).}

  @item{@rhombus(statinfo_meta.call_result_key): Packed, per-arity static
        information for the result value if the expression is used as
        a function to call; see @rhombus(statinfo_meta.unpack_call_result).}

  @item{@rhombus(statinfo_meta.dependent_result_key): Packed ``closure''
        to represent result static information within a @rhombus(statinfo_meta.call_result_key)
        that depends on static information from actual-argument expressions;
        see @rhombus(statinfo_meta.unpack_call_result). See also
        @rhombus(statinfo_meta.unpack_call_result_for).}

  @item{@rhombus(statinfo_meta.index_result_key): Packed static information
        for the result value if the expression is used with
        @rhombus([]) to access an element, potentially with static information
        for specific index values. See @rhombus(statinfo_meta.unpack_index_result).}

  @item{@rhombus(statinfo_meta.index_get_key): A @tech{function-like term}
        to call (instead of falling back to a generic dynamic
        dispatch) when the expression is used with @rhombus([]) to
        access an element. The term is combined with two arguments: the
        expression before @rhombus([]) and the expression within
        @rhombus([]).}

  @item{@rhombus(statinfo_meta.index_set_key): A @tech{function-like term}
        to call (instead of falling back to a generic dynamic
        dispatch) when the expression is used with @rhombus([]) to
        update an element. The term is combined with three arguments: the
        expression before @rhombus([]), the expression within
        @rhombus([]), and the expression to the right-hand side of an
        assignment.}

  @item{@rhombus(statinfo_meta.append_key): A @tech{function-like term}
        or a boxed function-like term  to call (instead of falling back to a generic dynamic
        dispatch) when the expression is used with @rhombus(++) to
        append the result of another expression. For a boxed term,
        the application will be guarded by a check to ensure that both
        arguments share the same @rhombus(append, ~datum) implementation.
        The term is combined with two arguments, which are the
        left-hand and right-hand expression arguments of @rhombus(++).}

  @item{@rhombus(statinfo_meta.contains_key): A @tech{function-like term}
        to call (instead of falling back to a generic dynamic
        dispatch) when the expression is used with @rhombus(in) to
        check whether an element is included. The term is combined with
        two arguments, which are the left-hand and right-hand expression
        arguments of @rhombus(in).}

  @item{@rhombus(statinfo_meta.dot_provider_key): An identifier
        bound by @rhombus(dot.macro) to
        implement the expression's behavior as a @tech(~doc: guide_doc){dot provider},
        a packed sequence of such identifiers, or a packed sequence mixing
        identifiers and packed sequences of identifiers. In the case of an overall
        sequence, the first element is used to find a dot provider, and if that
        element is itself a sequence, the dot providers are tried in order.
        The rest of an overall sequence records progressively less-specific
        dot providers, such as the dot providers for superclasses of a class
        or superinterfaces of an interface. Intersection (``or'') of overall sequences finds
        a shared tail, while union (``and'') of overall sequences combines elements pairwise.}

  @item{@rhombus(statinfo_meta.sequence_constructor_key): A @tech{function-like term}
        to call to specialize a sequence for forms like @rhombus(for), or @rhombus(#true) to
        indicate that no wrapper is needed, in which case the expression is
        assumed to be a sequence on its own. The term is combined with
        one argument, which is the expression for a sequence to be traversed.}

  @item{@rhombus(statinfo_meta.sequence_element_key): Packed static information
        for the elements of the expression as a sequence used with
        @rhombus(each, ~for_clause). For a sequence with
        multiple values in each element, the static information can
        map @rhombus(statinfo_meta.values_key) to a group of per-value
        static information. The number of static information must be
        consistent with the bindings, otherwise no static information
        will be propagated at all. When @rhombus(statinfo_meta.sequence_element_key)
        is not specified, @rhombus(each, ~for_clause) uses
        @rhombus(statinfo_meta.index_result_key).}

  @item{@rhombus(statinfo_meta.list_bounds_key): A group containing
        two elements, indicating a list with a minimum size given by the first
        element, and a maximum size for the second element or @rhombus(#false)
        if no maximum size is known.}

  @item{@rhombus(statinfo_meta.pairlist_bounds_key): Like
        @rhombus(statinfo_meta.list_bounds_key), but for a @tech(~doc: ref_doc){pair list}.}

  @item{@rhombus(statinfo_meta.maybe_key): Packed static
        information that applies to a non-@rhombus(#false) value. This
        information is exposed by @rhombus(!!), for example.}

  @item{@rhombus(statinfo_meta.flonum_key): A boolean indicating whether
        the value is a @tech(~doc: ref_doc){flonum}. Normally, this key is only present if it
        has a @rhombus(#true) value.}

  @item{@rhombus(statinfo_meta.fixnum_key): A boolean indicating whether
        the value is a @tech(~doc: ref_doc){fixnum}. Normally, this key is only present if it
        has a @rhombus(#true) value.}

  @item{@rhombus(statinfo_meta.values_key): A packed group of
        static information (see @rhombus(statinfo_meta.pack_group)),
        one for each value produced by a multiple-value expression.}

  @item{@rhombus(statinfo_meta.indirect_key): An identifier whose
        static information is lazily spliced in place of this key
        and identifier.}

  @item{@rhombus(statinfo_meta.never_key): Any value, but normally
        @rhombus(#true), where the presence of this key indicates
        the static information of @rhombus(Never, ~annot): a claim
        that no value is possible at run time.}

)

 See @secref(~doc: model_doc, "annotation-macro") for examples using some of these keys.

 A @deftech{function-like term} @rhombus(t, ~var) is combined with
 argument expressions in a
 @rhombus(#,(@rhombus(t, ~var))(#,(@rhombus(arg, ~var)), ...)) form,
 which is a function call when @rhombus(t, ~var) is an expression, but
 can be a macro invocation if @rhombus(t, ~var) is an identifier that is
 bound as an expression macro. This can be useful when, e.g.,
 @rhombus(t, ~var) needs to inspect the static information for
 @rhombus(arg, ~var)s and expand into more efficient implementations.

}


@doc(
  class_clause.macro 'static_info: $body; ...'
  interface_clause.macro 'static_info: $body; ...'
  veneer_clause.macro 'static_info: $body; ...'
){

 A clause form for @rhombus(class), @rhombus(interface), or @rhombus(veneer) that adds
 static information associated with the class or interface name as an
 annotation (i.e., static information for instances of the class or
 interface). The @rhombus(body) sequence should produce static
 information in unpacked form, like the form accepted by
 @rhombus(statinfo_meta.pack).

}
