(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** This file contains types related types/functions/values.
    @before 31.0-Gallium Most of these functions were in {!Cil}
*)

open Cil_types

(** @before 34.0-Selenium all these functions were at top level *)
module C : sig

  (* ************************************************************************* *)
  (** {2 Type Attributes} *)
  (* ************************************************************************* *)

  (** Returns all the attributes contained in a type. This requires a traversal
      of the type structure, in case of composite, enumeration and named types *)
  val get_attributes : typ -> attributes

  (** Add some attributes to a type. [push_qualifiers] determines if type
      qualifiers are pushed to the elements type. It defaults to [true] and
      should not be set to [false] unless you known what you are doing. In
      Frama-C this is useful for formals (see C11 6.7.6.3#7), so
      [push_qualifiers] is turned off when typing array formals before they are
      changed into pointers.

      @before 31.0-Gallium In Cil [push_qualifiers] was not present, which caused a
      bug in cabs2cil. Also [combine] was present and allowed to chose the
      function used to combine attributes, now it only uses
      {!Ast_attributes.add_list}.
  *)
  val add_attributes : ?push_qualifiers:bool -> attribute list -> typ -> typ

  (** Does the type have the given attribute. Does
      not recurse through pointer types, nor inside function prototypes.
  *)
  val has_attribute : string -> typ -> bool

  (** Does the type have the given qualifier. Handles the case of arrays, for
      which the qualifiers are actually carried by the type of the elements.
      It is always correct to call this function instead of {!has_attribute}.
      For l-values, both functions return the same results, as l-values cannot
      have array type.
  *)
  val has_qualifier : string -> typ -> bool

  (** [has_attribute_memory_block attr t] is [true] iff at least one component of
      an object of type [t] has attribute [attr]. In other words, it searches
      for [attr] under aggregates, but not under pointers.
  *)
  val has_attribute_memory_block : string -> typ -> bool

  (** Remove all attributes with the given names from a type. Note that this
      does not remove attributes from typedef and tag definitions, just from
      their uses (unfolding the type definition when needed).
      It only removes attributes of topmost type, i.e. does not
      recurse under pointers, arrays, ...
  *)
  val remove_attributes : string list -> typ -> typ

  (** Same as {!remove_attributes}, but remove any existing attribute from
      the type.
  *)
  val remove_all_attributes : typ -> typ

  (** Same as {!remove_attributes}, but recursively removes the given
      attributes from inner types as well. Mainly useful to check whether
      two types are equal modulo some attributes. See also
      {!Cil.typeDeepDropAllAttributes}, which will strip every single attribute
      from a type.
  *)
  val remove_attributes_deep : string list -> typ -> typ

  (** Remove all attributes relative to const, volatile and restrict attributes. *)
  val remove_qualifiers : typ -> typ

  (** Remove also qualifiers under Ptr and Arrays. *)
  val remove_qualifiers_deep : typ -> typ

  (** Remove all attributes relative to const, volatile and restrict attributes
      when building a C cast
  *)
  val remove_attributes_for_c_cast : typ -> typ

  (** Remove all attributes relative to const, volatile and restrict attributes
      when building a logic cast
  *)
  val remove_attributes_for_logic_type : typ -> typ

  (* ************************************************************************* *)
  (** {2 Utils functions} *)
  (* ************************************************************************* *)

  (** Unroll a type until it exposes a non [TNamed]. Will collect all attributes
      appearing in [TNamed] and add them to the final type using
      {!add_attributes}.
  *)
  val unroll : typ -> typ

  (** Same than {!unroll} but discard the final type attributes and only
      return its node. *)
  val unroll_node : typ -> typ_node

  (** Unroll typedefs, discarding all intermediate attribute. To be used only
      when one is interested in the shape of the type *)
  val unroll_skel : typ -> typ_node

  (** Unroll all the TNamed in a type (even under type constructors such as
      [TPtr], [TFun] or [TArray]. Does not unroll the types of fields in [TComp]
      types. Will collect all attributes *)
  val unroll_deep : typ -> typ

  (** Same than {!unroll_deep} but discard the final type attributes and only
      return its node. *)
  val unroll_deep_node : typ -> typ_node

  (* ************************************************************************* *)
  (** {2 Const Attribute} *)
  (* ************************************************************************* *)

  (** Check for ["const"] qualifier from the type of an l-value using
      {!has_attribute_memory_block}.
  *)
  val is_const : typ -> bool

  (* ************************************************************************* *)
  (** {2 Volatile Attribute} *)
  (* ************************************************************************* *)

  (** Check for ["volatile"] qualifier from the type of an l-value using
      {!has_attribute_memory_block}.
  *)
  val is_volatile : typ -> bool

  (* ************************************************************************* *)
  (** {2 Ghost Attribute} *)
  (* ************************************************************************* *)

  (** Add the ghost attribute to a type (does nothing if the type is already
      ghost).
  *)
  val add_ghost : typ -> typ

  (** Check for ["ghost"] qualifier from the type of an l-value (do not follow
      pointer)
  *)
  val is_ghost : typ -> bool

  (** Check if the received type is well-formed according to \ghost semantics, that is
      once the type is not ghost anymore, \ghost cannot appear again.
  *)
  val is_wellformed_ghost : typ -> bool

  (* ************************************************************************* *)
  (** {2 Type checkers} *)
  (* ************************************************************************* *)

  (** is the given type "void"? *)
  val is_void : typ -> bool

  (** is the given type "void *"? *)
  val is_void_ptr : typ -> bool

  (** True if the argument is [_Bool]. *)
  val is_bool : typ -> bool

  (** True if the argument is a plain character type (but neither [signed char]
      nor [unsigned char]).
  *)
  val is_char : typ -> bool

  (** True if the argument is a character type (i.e. plain, signed or unsigned). *)
  val is_any_char : typ -> bool

  (** True if the argument is a pointer to a plain character type (but neither
      [signed char] nor [unsigned char]).
  *)
  val is_char_ptr : typ -> bool

  (** True if the argument is a pointer to a character type (i.e. plain, signed or
      unsigned).
  *)
  val is_any_char_ptr : typ -> bool

  (** True if the argument is a pointer to a constant character type, e.g. a
      string literal.
  *)
  val is_char_const_ptr : typ -> bool

  (** True if the argument is a short type (i.e. signed or unsigned). *)
  val is_short : typ -> bool

  (** True if the argument is an integral type (i.e. integer or enum). *)
  val is_integral : typ -> bool

  (** True if the argument is [intptr_t] (but _not_ its underlying integer type). *)
  val is_intptr_t : typ -> bool

  (** True if the argument is [uintptr_t] (but _not_ its underlying integer type). *)
  val is_uintptr_t : typ -> bool

  (** True if the argument is a floating point type. *)
  val is_float : typ -> bool

  (** True if the argument is a long double type. *)
  val is_long_double : typ -> bool

  (** True if the argument is an arithmetic type (i.e. integer, enum or floating
      point.
  *)
  val is_arithmetic : typ -> bool

  (** True if the argument is a pointer type. *)
  val is_ptr : typ -> bool

  (** True if the argument is an integral or pointer type. *)
  val is_integral_or_pointer : typ -> bool

  (** True if the argument is an array type. *)
  val is_array : typ -> bool

  (** True if the argument is an array type without size. *)
  val is_unsized_array : typ -> bool

  (** True if the argument is a sized array type. *)
  val is_sized_array : typ -> bool

  (** True if the argument is an array of a character type (i.e. plain, signed or
      unsigned).
  *)
  val is_char_array : typ -> bool

  (** True if the argument is an array of a character type (i.e. plain, signed or
      unsigned).
  *)
  val is_any_char_array : typ -> bool

  (** True if the argument is an array of wchar_t. Can only be used after
      Machdep has been set.
      @since 32.0-Germanium
  *)
  val is_wchar_array : typ -> bool

  (** True if the argument is a function type. *)
  val is_fun : typ -> bool

  (** True if the argument is a variadic function type.
      @since 34.0-Selenium
  *)
  val is_variadic : typ -> bool

  (** True if the argument is a function pointer type. *)
  val is_fun_ptr : typ -> bool

  (** True if the argument is a pointer {i or} a function type.
      @since 34.0-Selenium
  *)
  val is_fun_or_ptr : typ -> bool

  (** True if the argument is a scalar type (i.e. integral, enum, floating point
      or pointer.
  *)
  val is_scalar : typ -> bool

  (** True if the argument is an object type (i.e. not a function type). *)
  val is_object : typ -> bool

  (** True if the argument is an object pointer type.
      @since 34.0-Selenium
  *)
  val is_object_ptr : typ -> bool

  (** True if the argument is a struct. *)
  val is_struct : typ -> bool

  (** True if the argument is a type that directly (modulo name) contains a
      bitfield.
      @since 32.0-Germanium
  *)
  val has_bitfield : typ -> bool

  (** True if the argument is a union type. *)
  val is_union : typ -> bool

  (** True if the argument is a struct or union type. *)
  val is_struct_or_union : typ -> bool

  (** Check if a type is a transparent union, and return the first field. *)
  val is_transparent_union : typ -> fieldinfo option

  (** True if the argument denotes the type of [...] in a variadic function. *)
  val is_variadic_list : typ -> bool

  (* ************************************************************************* *)
  (** {2 Type access} *)
  (* ************************************************************************* *)

  (** Returns the type of the array elements of the given type.
      @raise AbortFatal it is not an array type.
  *)
  val direct_array_element : typ -> typ

  (** Returns the elements type using {!direct_array_element}, but if the
      resulting type is an array, recursively call {!array_element}.
  *)
  val array_element : typ -> typ

  (** Returns the type directly pointed by the given type.
      @raise AbortFatal it is not a pointer type.
  *)
  val direct_pointed : typ -> typ

  (** Returns the pointed type using {!direct_pointed}, but if the resulting
      type is an array, returns the element type instead using {!array_element}
  *)
  val pointed : typ -> typ

  (** Returns the type of the array elements of the given type, and the size
      of the array, if any.
      @raise AbortFatal it is not an array type.
      @before 31.0-Gallium In Cil this function applied {!Cil.constFoldToInt} on
      array's size and returned a [Z.t option].
  *)
  val array_elem_type_and_size : typ -> typ * exp option
end

(* ************************************************************************* *)
(** {2 Type Attributes} *)
(* ************************************************************************* *)

(** Returns all the attributes contained in a type. This requires a traversal
    of the type structure, in case of composite, enumeration and named types *)
val get_attributes : typ -> attributes
[@@deprecated "Use Ast_types.C.get_attributes instead."]
[@@migrate { repl = Rel.C.get_attributes }]

(** Add some attributes to a type. [push_qualifiers] determines if type
    qualifiers are pushed to the elements type. It defaults to [true] and
    should not be set to [false] unless you known what you are doing. In
    Frama-C this is useful for formals (see C11 6.7.6.3#7), so
    [push_qualifiers] is turned off when typing array formals before they are
    changed into pointers.

    @before 31.0-Gallium In Cil [push_qualifiers] was not present, which caused a
    bug in cabs2cil. Also [combine] was present and allowed to chose the
    function used to combine attributes, now it only uses
    {!Ast_attributes.add_list}.
*)
val add_attributes : ?push_qualifiers:bool -> attribute list -> typ -> typ
[@@deprecated "Use Ast_types.C.add_attributes instead."]
[@@migrate { repl = Rel.C.add_attributes }]

(** Does the type have the given attribute. Does
    not recurse through pointer types, nor inside function prototypes.
*)
val has_attribute : string -> typ -> bool
[@@deprecated "Use Ast_types.C.has_attribute instead."]
[@@migrate { repl = Rel.C.has_attribute }]

(** Does the type have the given qualifier. Handles the case of arrays, for
    which the qualifiers are actually carried by the type of the elements.
    It is always correct to call this function instead of {!has_attribute}.
    For l-values, both functions return the same results, as l-values cannot
    have array type.
*)
val has_qualifier : string -> typ -> bool
[@@deprecated "Use Ast_types.C.has_qualifier instead."]
[@@migrate { repl = Rel.C.has_qualifier }]

(** [has_attribute_memory_block attr t] is [true] iff at least one component of
    an object of type [t] has attribute [attr]. In other words, it searches
    for [attr] under aggregates, but not under pointers.
*)
val has_attribute_memory_block : string -> typ -> bool
[@@deprecated "Use Ast_types.C.has_attribute_memory_block instead."]
[@@migrate { repl = Rel.C.has_attribute_memory_block }]

(** Remove all attributes with the given names from a type. Note that this
    does not remove attributes from typedef and tag definitions, just from
    their uses (unfolding the type definition when needed).
    It only removes attributes of topmost type, i.e. does not
    recurse under pointers, arrays, ...
*)
val remove_attributes : string list -> typ -> typ
[@@deprecated "Use Ast_types.C.remove_attributes instead."]
[@@migrate { repl = Rel.C.remove_attributes }]

(** Same as {!remove_attributes}, but remove any existing attribute from
    the type.
*)
val remove_all_attributes : typ -> typ
[@@deprecated "Use Ast_types.C.remove_all_attributes instead."]
[@@migrate { repl = Rel.C.remove_all_attributes }]

(** Same as {!remove_attributes}, but recursively removes the given
    attributes from inner types as well. Mainly useful to check whether
    two types are equal modulo some attributes. See also
    {!Cil.typeDeepDropAllAttributes}, which will strip every single attribute
    from a type.
*)
val remove_attributes_deep : string list -> typ -> typ
[@@deprecated "Use Ast_types.C.remove_attributes_deep instead."]
[@@migrate { repl = Rel.C.remove_attributes_deep }]

(** Remove all attributes relative to const, volatile and restrict attributes. *)
val remove_qualifiers : typ -> typ
[@@deprecated "Use Ast_types.C.remove_qualifiers instead."]
[@@migrate { repl = Rel.C.remove_qualifiers }]

(** Remove also qualifiers under Ptr and Arrays. *)
val remove_qualifiers_deep : typ -> typ
[@@deprecated "Use Ast_types.C.remove_qualifiers_deep instead."]
[@@migrate { repl = Rel.C.remove_qualifiers_deep }]

(** Remove all attributes relative to const, volatile and restrict attributes
    when building a C cast
*)
val remove_attributes_for_c_cast : typ -> typ
[@@deprecated "Use Ast_types.C.remove_attributes_for_c_cast instead."]
[@@migrate { repl = Rel.C.remove_attributes_for_c_cast }]

(** Remove all attributes relative to const, volatile and restrict attributes
    when building a logic cast
*)
val remove_attributes_for_logic_type : typ -> typ
[@@deprecated "Use Ast_types.C.remove_attributes_for_logic_type instead."]
[@@migrate { repl = Rel.C.remove_attributes_for_logic_type }]

(* ************************************************************************* *)
(** {2 Utils functions} *)
(* ************************************************************************* *)

(** Unroll a type until it exposes a non [TNamed]. Will collect all attributes
    appearing in [TNamed] and add them to the final type using
    {!add_attributes}.
*)
val unroll : typ -> typ
[@@deprecated "Use Ast_types.C.unroll instead."]
[@@migrate { repl = Rel.C.unroll }]

(** Same than {!unroll} but discard the final type attributes and only
    return its node. *)
val unroll_node : typ -> typ_node
[@@deprecated "Use Ast_types.C.unroll_node instead."]
[@@migrate { repl = Rel.C.unroll_node }]

(** Unroll typedefs, discarding all intermediate attribute. To be used only
    when one is interested in the shape of the type *)
val unroll_skel : typ -> typ_node
[@@deprecated "Use Ast_types.C.unroll_skel instead."]
[@@migrate { repl = Rel.C.unroll_skel }]

(** Unroll all the TNamed in a type (even under type constructors such as
    [TPtr], [TFun] or [TArray]. Does not unroll the types of fields in [TComp]
    types. Will collect all attributes *)
val unroll_deep : typ -> typ
[@@deprecated "Use Ast_types.C.unroll_deep instead."]
[@@migrate { repl = Rel.C.unroll_deep }]

(** Same than {!unroll_deep} but discard the final type attributes and only
    return its node. *)
val unroll_deep_node : typ -> typ_node
[@@deprecated "Use Ast_types.C.unroll_deep_node instead."]
[@@migrate { repl = Rel.C.unroll_deep_node }]

(* ************************************************************************* *)
(** {2 Const Attribute} *)
(* ************************************************************************* *)

(** Check for ["const"] qualifier from the type of an l-value using
    {!has_attribute_memory_block}.
*)
val is_const : typ -> bool
[@@deprecated "Use Ast_types.C.is_const instead."]
[@@migrate { repl = Rel.C.is_const }]

(* ************************************************************************* *)
(** {2 Volatile Attribute} *)
(* ************************************************************************* *)

(** Check for ["volatile"] qualifier from the type of an l-value using
    {!has_attribute_memory_block}.
*)
val is_volatile : typ -> bool
[@@deprecated "Use Ast_types.C.is_volatile instead."]
[@@migrate { repl = Rel.C.is_volatile }]

(* ************************************************************************* *)
(** {2 Ghost Attribute} *)
(* ************************************************************************* *)

(** Add the ghost attribute to a type (does nothing if the type is already
    ghost).
*)
val add_ghost : typ -> typ
[@@deprecated "Use Ast_types.C.add_ghost instead."]
[@@migrate { repl = Rel.C.add_ghost }]

(** Check for ["ghost"] qualifier from the type of an l-value (do not follow
    pointer)
*)
val is_ghost : typ -> bool
[@@deprecated "Use Ast_types.C.is_ghost instead."]
[@@migrate { repl = Rel.C.is_ghost }]

(** Check if the received type is well-formed according to \ghost semantics, that is
    once the type is not ghost anymore, \ghost cannot appear again.
*)
val is_wellformed_ghost : typ -> bool
[@@deprecated "Use Ast_types.C.is_wellformed_ghost instead."]
[@@migrate { repl = Rel.C.is_wellformed_ghost }]

(* ************************************************************************* *)
(** {2 Type checkers} *)
(* ************************************************************************* *)

(** is the given type "void"? *)
val is_void : typ -> bool
[@@deprecated "Use Ast_types.C.is_void instead."]
[@@migrate { repl = Rel.C.is_void }]

(** is the given type "void *"? *)
val is_void_ptr : typ -> bool
[@@deprecated "Use Ast_types.C.is_void_ptr instead."]
[@@migrate { repl = Rel.C.is_void_ptr }]

(** True if the argument is [_Bool]. *)
val is_bool : typ -> bool
[@@deprecated "Use Ast_types.C.is_bool instead."]
[@@migrate { repl = Rel.C.is_bool }]

(** True if the argument is a plain character type (but neither [signed char]
    nor [unsigned char]).
*)
val is_char : typ -> bool
[@@deprecated "Use Ast_types.C.is_char instead."]
[@@migrate { repl = Rel.C.is_char }]

(** True if the argument is a character type (i.e. plain, signed or unsigned). *)
val is_any_char : typ -> bool
[@@deprecated "Use Ast_types.C.is_any_char instead."]
[@@migrate { repl = Rel.C.is_any_char }]

(** True if the argument is a pointer to a plain character type (but neither
    [signed char] nor [unsigned char]).
*)
val is_char_ptr : typ -> bool
[@@deprecated "Use Ast_types.C.is_char_ptr instead."]
[@@migrate { repl = Rel.C.is_char_ptr }]

(** True if the argument is a pointer to a character type (i.e. plain, signed or
    unsigned).
*)
val is_any_char_ptr : typ -> bool
[@@deprecated "Use Ast_types.C.is_any_char_ptr instead."]
[@@migrate { repl = Rel.C.is_any_char_ptr }]

(** True if the argument is a pointer to a constant character type, e.g. a
    string literal.
*)
val is_char_const_ptr : typ -> bool
[@@deprecated "Use Ast_types.C.is_char_const_ptr instead."]
[@@migrate { repl = Rel.C.is_char_const_ptr }]

(** True if the argument is a short type (i.e. signed or unsigned). *)
val is_short : typ -> bool
[@@deprecated "Use Ast_types.C.is_short instead."]
[@@migrate { repl = Rel.C.is_short }]

(** True if the argument is an integral type (i.e. integer or enum). *)
val is_integral : typ -> bool
[@@deprecated "Use Ast_types.C.is_integral instead."]
[@@migrate { repl = Rel.C.is_integral }]

(** True if the argument is [intptr_t] (but _not_ its underlying integer type). *)
val is_intptr_t : typ -> bool
[@@deprecated "Use Ast_types.C.is_intptr_t instead."]
[@@migrate { repl = Rel.C.is_intptr_t }]

(** True if the argument is [uintptr_t] (but _not_ its underlying integer type). *)
val is_uintptr_t : typ -> bool
[@@deprecated "Use Ast_types.C.is_uintptr_t instead."]
[@@migrate { repl = Rel.C.is_uintptr_t }]

(** True if the argument is a floating point type. *)
val is_float : typ -> bool
[@@deprecated "Use Ast_types.C.is_float instead."]
[@@migrate { repl = Rel.C.is_float }]

(** True if the argument is a long double type. *)
val is_long_double : typ -> bool
[@@deprecated "Use Ast_types.C.is_long_double instead."]
[@@migrate { repl = Rel.C.is_long_double }]

(** True if the argument is an arithmetic type (i.e. integer, enum or floating
    point.
*)
val is_arithmetic : typ -> bool
[@@deprecated "Use Ast_types.C.is_arithmetic instead."]
[@@migrate { repl = Rel.C.is_arithmetic }]

(** True if the argument is a pointer type. *)
val is_ptr : typ -> bool
[@@deprecated "Use Ast_types.C.is_ptr instead."]
[@@migrate { repl = Rel.C.is_ptr }]

(** True if the argument is an integral or pointer type. *)
val is_integral_or_pointer : typ -> bool
[@@deprecated "Use Ast_types.C.is_integral_or_pointer instead."]
[@@migrate { repl = Rel.C.is_integral_or_pointer }]

(** True if the argument is an array type. *)
val is_array : typ -> bool
[@@deprecated "Use Ast_types.C.is_array instead."]
[@@migrate { repl = Rel.C.is_array }]

(** True if the argument is an array type without size. *)
val is_unsized_array : typ -> bool
[@@deprecated "Use Ast_types.C.is_unsized_array instead."]
[@@migrate { repl = Rel.C.is_unsized_array }]

(** True if the argument is a sized array type. *)
val is_sized_array : typ -> bool
[@@deprecated "Use Ast_types.C.is_sized_array instead."]
[@@migrate { repl = Rel.C.is_sized_array }]

(** True if the argument is an array of a character type (i.e. plain, signed or
    unsigned).
*)
val is_char_array : typ -> bool
[@@deprecated "Use Ast_types.C.is_char_array instead."]
[@@migrate { repl = Rel.C.is_char_array }]

(** True if the argument is an array of a character type (i.e. plain, signed or
    unsigned).
*)
val is_any_char_array : typ -> bool
[@@deprecated "Use Ast_types.C.is_any_char_array instead."]
[@@migrate { repl = Rel.C.is_any_char_array }]

(** True if the argument is an array of wchar_t. Can only be used after
    Machdep has been set.
    @since 32.0-Germanium
*)
val is_wchar_array : typ -> bool
[@@deprecated "Use Ast_types.C.is_wchar_array instead."]
[@@migrate { repl = Rel.C.is_wchar_array }]

(** True if the argument is a function type. *)
val is_fun : typ -> bool
[@@deprecated "Use Ast_types.C.is_fun instead."]
[@@migrate { repl = Rel.C.is_fun }]

(** True if the argument is a variadic function type.
    @since 33.0-Arsenic
*)
val is_variadic : typ -> bool
[@@deprecated "Use Ast_types.C.is_variadic instead."]
[@@migrate { repl = Rel.C.is_variadic }]

(** True if the argument is a function pointer type. *)
val is_fun_ptr : typ -> bool
[@@deprecated "Use Ast_types.C.is_fun_ptr instead."]
[@@migrate { repl = Rel.C.is_fun_ptr }]

(** True if the argument is a pointer {i or} a function type.
    @since 33.0-Arsenic
*)
val is_fun_or_ptr : typ -> bool
[@@deprecated "Use Ast_types.C.is_fun_or_ptr instead."]
[@@migrate { repl = Rel.C.is_fun_or_ptr }]

(** True if the argument is a scalar type (i.e. integral, enum, floating point
    or pointer.
*)
val is_scalar : typ -> bool
[@@deprecated "Use Ast_types.C.is_scalar instead."]
[@@migrate { repl = Rel.C.is_scalar }]

(** True if the argument is an object type (i.e. not a function type). *)
val is_object : typ -> bool
[@@deprecated "Use Ast_types.C.is_object instead."]
[@@migrate { repl = Rel.C.is_object }]

(** True if the argument is an object pointer type.
    @since 33.0-Arsenic
*)
val is_object_ptr : typ -> bool
[@@deprecated "Use Ast_types.C.is_object_ptr instead."]
[@@migrate { repl = Rel.C.is_object_ptr }]

(** True if the argument is a struct. *)
val is_struct : typ -> bool
[@@deprecated "Use Ast_types.C.is_struct instead."]
[@@migrate { repl = Rel.C.is_struct }]

(** True if the argument is a type that directly (modulo name) contains a
    bitfield.
    @since 32.0-Germanium
*)
val has_bitfield : typ -> bool
[@@deprecated "Use Ast_types.C.has_bitfield instead."]
[@@migrate { repl = Rel.C.has_bitfield }]

(** True if the argument is a union type. *)
val is_union : typ -> bool
[@@deprecated "Use Ast_types.C.is_union instead."]
[@@migrate { repl = Rel.C.is_union }]

(** True if the argument is a struct or union type. *)
val is_struct_or_union : typ -> bool
[@@deprecated "Use Ast_types.C.is_struct_or_union instead."]
[@@migrate { repl = Rel.C.is_struct_or_union }]

(** Check if a type is a transparent union, and return the first field. *)
val is_transparent_union : typ -> fieldinfo option
[@@deprecated "Use Ast_types.C.is_transparent_union instead."]
[@@migrate { repl = Rel.C.is_transparent_union }]

(** True if the argument denotes the type of [...] in a variadic function. *)
val is_variadic_list : typ -> bool
[@@deprecated "Use Ast_types.C.is_variadic_list instead."]
[@@migrate { repl = Rel.C.is_variadic_list }]

(* ************************************************************************* *)
(** {2 Type access} *)
(* ************************************************************************* *)

(** Returns the type of the array elements of the given type.
    @raise AbortFatal if argument is not an array type.
*)
val direct_element_type : typ -> typ
[@@deprecated "Use Ast_types.C.direct_array_element instead."]
[@@migrate { repl = Rel.C.direct_array_element }]

(** Returns the elements type using {!direct_element_type}, but if the resulting
    type is an array, recursively call {!element_type}.
*)
val element_type : typ -> typ
[@@deprecated "Use Ast_types.C.array_element instead."]
[@@migrate { repl = Rel.C.array_element }]

(** Returns the type directly pointed by the given type.
    @raise AbortFatal it is not a pointer type.
*)
val direct_pointed_type : typ -> typ
[@@deprecated "Use Ast_types.C.direct_pointed instead."]
[@@migrate { repl = Rel.C.direct_pointed }]

(** Returns the pointed type using {!direct_pointed}, but if the resulting
    type is an array, returns the element type instead using {!element_type}
*)
val pointed_type : typ -> typ
[@@deprecated "Use Ast_types.C.pointed instead."]
[@@migrate { repl = Rel.C.pointed }]

(** Returns the type of the array elements of the given type, and the size
    of the array, if any.
    @raise AbortFatal it is not an array type.
    @before 31.0-Gallium In Cil this function applied {!Cil.constFoldToInt} on
    array's size and returned a [Z.t option].
*)
val array_elem_type_and_size : typ -> typ * exp option
[@@deprecated "Use Ast_types.C.array_elem_type_and_size instead."]
[@@migrate { repl = Rel.C.array_elem_type_and_size }]


(* ************************************************************************* *)
(** {2 Logic Types} *)
(* ************************************************************************* *)

(** This module contains all functions related to logic types.
    Most of these functions where moved from {!Logic_const} or {!Logic_utils}
    and renamed for better consistency.
    @since 34.0-Selenium
*)
module Acsl : sig

  (** instantiate type variables in a logic type. *)
  val instantiate : (string * logic_type) list -> logic_type -> logic_type

  (** @return [true] if the logic type definition can be expanded. *)
  val is_unrollable_ltdef : logic_type_info -> bool

  (** expands logic type definitions only.
      To expands both logic part and C part, uses {!Ast_types.Acsl.unroll}.
  *)
  val unroll_ltdef : logic_type -> logic_type

  (** Expands logic type definitions. If the [unroll_typedef] flag is set to
      [true] (this is the default), C typedef will be expanded as well using
      {!Ast_types.Acsl.unroll_ltdef}.
  *)
  val unroll : ?unroll_typedef:bool -> logic_type -> logic_type

  (** {3 tests and extraction of element type} *)

  (** [fold_plain_ctype ~default f t] is [~default] for pure logic types and the
      result of [f] for C types.
  *)
  val fold_plain_ctype : default:'a -> (typ -> 'a) -> logic_type -> 'a

  (** [true] if the argument is not a set type. *)
  val is_plain : logic_type -> bool

  (** returns [true] if the type is a [set<t>]. *)
  val is_plain_set : logic_type -> bool

  (** [plain_or_set f t] applies [f] to [t] or to the type of elements of [t]
      if it is a set type.
  *)
  val plain_or_set : (logic_type -> 'a) -> logic_type -> 'a

  (** [plain_or_set_ctype test typ] is [false] for pure logic types and the
      result of test for C types. In case of a set type, the function tests
      the element type.
  *)
  val plain_or_set_ctype : (typ -> bool) -> logic_type -> bool

  (** @return true if the argument is a [Lboolean] (uses
      {!Ast_types.Acsl.unroll_ltdef} if needed).
  *)
  val is_logic_boolean : logic_type -> bool

  (** {4 tests for direct type}
      [is_plain_xxx t] returns true iff [t] is a [xxx] (and not a [set<xxx>].
      Uses {!Ast_types.Acsl.unroll_ltdef} if needed.
  *)

  (** Check for ["volatile"] qualifier from a logic type using
      {!C.is_volatile}.
  *)
  val is_plain_volatile : logic_type -> bool

  (** True if the argument is the type for reified C types. *)
  val is_plain_typetag : logic_type -> bool

  (** True if the argument is a boolean type, either integral C type
      or mathematical boolean one.
  *)
  val is_plain_boolean : logic_type -> bool

  (** True if the argument is [_Bool] or [Lboolean]. *)
  val is_plain_pure_boolean : logic_type -> bool

  (** True if the argument is an integral type (i.e. integer or enum), either C
      or mathematical one.
  *)
  val is_plain_integral : logic_type -> bool

  (** True if the argument is a floating point type. *)
  val is_plain_float : logic_type -> bool

  (** True if the argument is the logic 'real' type. *)
  val is_plain_real : logic_type -> bool

  (** True if the argument is a C floating point type or logic 'real' type. *)
  val is_plain_real_or_float : logic_type -> bool

  (** True if the argument is a logic arithmetic type (i.e. integer, enum or
      floating point, either C or mathematical one.
  *)
  val is_plain_arithmetic : logic_type -> bool

  (** True if the argument is a pointer type. Expands the logic type
      definition if necessary.
  *)
  val is_plain_ptr : logic_type -> bool

  (** True if the argument is an array type. Expands the logic type
      definition if necessary.
  *)
  val is_plain_array : logic_type -> bool

  (** True if the argument is the logic function type. Expands the logic type
      definition if necessary.
  *)
  val is_plain_fun : logic_type -> bool

  (** True if the argument is the logic function pointer type. Expands the logic
      type definition if necessary.
  *)
  val is_plain_fun_ptr : logic_type -> bool

  (** True if the argument is a pointer {i or} function type.
      Expands the logic type definition if necessary.
  *)
  val is_plain_fun_or_ptr : logic_type -> bool

  (** Returns [true] if the type is a list<t>. *)
  val is_plain_list : logic_type -> bool

  (** {4 tests for potential sets}
      [is_xxx t] returns true iff [t] is a [xxx] _or_ a set of [xxx]
  *)

  val is_arithmetic : logic_type -> bool

  val is_integral : logic_type -> bool

  (** true for boolean or bool only.
      @since Frama-C+dev
  *)
  val is_pure_boolean: logic_type -> bool

  (** true for booleans or integral types.
      @since Frama-C+dev
  *)
  val is_boolean : logic_type -> bool

  val is_fun_ptr : logic_type -> bool

  val is_array : logic_type -> bool

  val is_ptr : logic_type -> bool

  val is_char : logic_type -> bool

  val is_any_char : logic_type -> bool

  val is_void : logic_type -> bool

  val is_void_ptr : logic_type -> bool

  (** {4 constructors} *)

  (** [make_list t] returns the type list<[t]>. *)
  val make_list : logic_type -> logic_type

  (** converts a type into the corresponding set type if needed. Does nothing
      if the argument is already a set type.
  *)
  val make_set : logic_type -> logic_type

  (** [make_arrow args rt] returns a [rt] if [args] is empty or the
      corresponding [Larrow] type.
  *)
  val make_arrow : logic_var list -> logic_type -> logic_type

  (** [set_lifting ~source ~lift] returns [source] if it is already a set type,
      or if [lift] is not a set type, and [set<source>] if [lift] is a set type
      and [source] is not.

      @before Frama-C+dev this function was named set_conversion and did not take labels.
  *)
  val set_lifting : source:logic_type -> lift:logic_type -> logic_type

  (** [transform_element f t] is the same as
      [set_conversion (plain_or_set f t) t]
  *)
  val transform_element : (logic_type -> logic_type) -> logic_type -> logic_type

  (** {4 extract elements} *)

  (** returns the type of elements of a list type.
      @raise Failure if the input type is not a list type.
  *)
  val list_element : logic_type -> logic_type

  (** returns the type of elements of a set type.
      @raise Failure if the input type is not a set type.
  *)
  val set_element : logic_type -> logic_type

  (** returns the type of the element pointed to by the type. If the
      source type is a set of pointers, returns a set of elements.
  *)
  val direct_pointed : logic_type -> logic_type

  (** same as {!Ast_types.Acsl.direct_pointed} but for arrays (or set of
      arrays). *)
  val direct_array_element : logic_type -> logic_type

  (** {4 Type conversions} *)

  (** @return the equivalent C type.
      @raise Failure if the type is purely logical
  *)
  val get_ctype : logic_type -> typ

  (** removes qualifiers if logic_type is a C type, identity otherwise. *)
  val remove_qualifiers : logic_type -> logic_type

  val direct_pointed_ctype : logic_type -> typ

  val direct_array_element_ctype : logic_type -> typ

  val arithmetic_conversion : logic_type -> logic_type -> logic_type

  (** {4 deprecated functions, do not use in new developments} *)

  (** superseded by {!set_lifting} *)
  val set_conversion: logic_type -> logic_type -> logic_type
  [@@ deprecated "Use Ast_types.Acsl.set_lifting instead"]
  [@@ migrate { repl = fun x y -> Ast_types.Acsl.set_lifting ~source:x ~lift:y }]
end

(** Expands logic type definitions. If the [unroll_typedef] flag is set to
    [true] (this is the default), C typedef will be expanded as well using
    {!Ast_types.Acsl.unroll_ltdef}.
*)
val unroll_logic : ?unroll_typedef:bool -> logic_type -> logic_type
[@@deprecated "Use Ast_types.Acsl.unroll instead"]
[@@migrate { repl = Rel.Acsl.unroll }]

(** Check for ["volatile"] qualifier from a logic type using {!is_volatile}. *)
val is_logic_volatile : logic_type -> bool
[@@deprecated "Use Ast_types.Acsl.is_plain_volatile instead"]
[@@migrate { repl = Rel.Acsl.is_plain_volatile }]

(** True if the argument is the type for reified C types. *)
val is_logic_typetag : logic_type -> bool
[@@deprecated "Use Ast_types.Acsl.is_plain_typetag instead"]
[@@migrate { repl = Rel.Acsl.is_plain_typetag }]

(** True if the argument is a boolean type, either integral C type or
    mathematical boolean one.
*)
val is_logic_boolean : logic_type -> bool
[@@deprecated "Use Ast_types.Acsl.is_plain_boolean instead"]
[@@migrate { repl = Rel.Acsl.is_plain_boolean }]

(** True if the argument is [_Bool] or [Lboolean]. *)
val is_logic_pure_boolean : logic_type -> bool
[@@deprecated "Use Ast_types.Acsl.is_plain_pure_boolean instead"]
[@@migrate { repl = Rel.Acsl.is_plain_pure_boolean }]

(** True if the argument is an integral type (i.e. integer or enum), either C or
    mathematical one.
*)
val is_logic_integral : logic_type -> bool
[@@deprecated "Use Ast_types.Acsl.is_plain_integral instead"]
[@@migrate { repl = Rel.Acsl.is_plain_integral }]

(** True if the argument is a floating point type. *)
val is_logic_float : logic_type -> bool
[@@deprecated "Use Ast_types.Acsl.is_plain_float instead"]
[@@migrate { repl = Rel.Acsl.is_plain_float }]

(** True if the argument is the logic 'real' type. *)
val is_logic_real : logic_type -> bool
[@@deprecated "Use Ast_types.Acsl.is_plain_real instead"]
[@@migrate { repl = Rel.Acsl.is_plain_real }]

(** True if the argument is a C floating point type or logic 'real' type. *)
val is_logic_real_or_float : logic_type -> bool
[@@deprecated "Use Ast_types.Acsl.is_plain_real_or_float instead"]
[@@migrate { repl = Rel.Acsl.is_plain_real_or_float }]

(** True if the argument is a logic arithmetic type (i.e. integer, enum or
    floating point, either C or mathematical one.
*)
val is_logic_arithmetic : logic_type -> bool
[@@deprecated "Use Ast_types.Acsl.is_plain_arithmetic instead"]
[@@migrate { repl = Rel.Acsl.is_plain_arithmetic }]

(** True if the argument is a pointer type. Expands the logic type
    definition if necessary.
    @since 33.0-Arsenic
*)
val is_logic_ptr : logic_type -> bool
[@@deprecated "Use Ast_types.Acsl.is_plain_ptr instead"]
[@@migrate { repl = Rel.Acsl.is_plain_ptr }]

(** True if the argument is the logic function type. Expands the logic type
    definition if necessary.
*)
val is_logic_fun : logic_type -> bool
[@@deprecated "Use Ast_types.Acsl.is_plain_fun instead"]
[@@migrate { repl = Rel.Acsl.is_plain_fun }]

(** True if the argument is the logic function pointer type. Expands the logic
    type definition if necessary.
*)
val is_logic_fun_ptr : logic_type -> bool
[@@deprecated "Use Ast_types.Acsl.is_plain_fun_ptr instead"]
[@@migrate { repl = Rel.Acsl.is_plain_fun_ptr }]

(** True if the argument is a pointer {i or} function type.
    Expands the logic type definition if necessary.
    @since 33.0-Arsenic
*)
val is_logic_fun_or_ptr : logic_type -> bool
[@@deprecated "Use Ast_types.Acsl.is_plain_fun_or_ptr instead"]
[@@migrate { repl = Rel.Acsl.is_plain_fun_or_ptr }]
