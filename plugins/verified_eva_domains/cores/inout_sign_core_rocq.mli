
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module type EqLtLe =
 sig
  type t
 end

module MakeOrderTac :
 functor (O:EqLtLe) ->
 functor (P:sig
 end) ->
 sig
 end

module Pos :
 sig
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

  val succ_double_mask : mask -> mask

  val double_mask : mask -> mask

  val double_pred_mask : Zarith_shim.z -> mask

  val sub_mask : Zarith_shim.z -> Zarith_shim.z -> mask

  val sub_mask_carry : Zarith_shim.z -> Zarith_shim.z -> mask
 end

module Coq_Pos :
 sig
  val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module N :
 sig
  val coq_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
 end

module Z :
 sig
  val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val find : ('a1 -> bool) -> 'a1 list -> 'a1 option

type base_id = Zarith_shim.z

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type sign = { s_pos : bool; s_zero : bool; s_neg : bool }

val s_top : sign

val s_pos_or_zero : sign

val s_posv : sign

val s_neg_or_zero : sign

val s_negv : sign

val s_zerov : sign

val s_non_zero : sign

val s_empty : sign

val sign_eqb : sign -> sign -> bool

val ge_zero : sign -> bool

val le_zero : sign -> bool

val s_is_included : sign -> sign -> bool

val s_join : sign -> sign -> sign

val s_narrow : sign -> sign -> sign option

val inject_int : Zarith_shim.z -> sign

val neg_unop : sign -> sign

val bitwise_not_signed : sign -> sign

val logical_not : sign -> sign

val plus : sign -> sign -> sign

val mul : sign -> sign -> sign

val cdiv : sign -> sign -> sign

val cmod : sign -> sign -> sign

val bitwise_and : sign -> sign -> sign

val bitwise_or : sign -> sign -> sign

val bitwise_xor : sign -> sign -> sign

val logical_and : sign -> sign -> sign

val logical_or : sign -> sign -> sign

type irange = { ir_bits : Zarith_shim.z; ir_signed : bool }

val ir_min : irange -> Zarith_shim.z

val ir_max : irange -> Zarith_shim.z

val range_inclusion : irange -> irange -> bool

val wrap : irange -> Zarith_shim.z -> Zarith_shim.z

type binop =
| BPlusA
| BMinusA
| BMult
| BDiv
| BMod
| BShiftlt
| BShiftrt
| BLt
| BGt
| BLe
| BGe
| BEq
| BNe
| BBAnd
| BBXor
| BBOr
| BLAnd
| BLOr
| BOther

val bitwise_not : irange option -> sign -> sign

val forward_binop : binop -> sign -> sign -> sign option

val rewrap_integer : irange -> sign -> sign

type scalar_typ =
| TSInt of irange
| TSOther

val forward_cast : scalar_typ -> scalar_typ -> sign -> sign

type sign_truth =
| STFalse
| STUnknown of sign
| STTrue

val assume_non_zero : sign -> sign_truth

type rel =
| RLt
| RGt
| RLe
| RGe
| REq
| RNe

val rel_opposite : rel -> rel

val rel_symmetric : rel -> rel

val reduced : sign option -> sign option option

val backward_comp_right : rel -> sign -> sign -> sign option option

val binop_rel : binop -> rel option

val backward_binop :
  binop -> sign -> sign -> sign -> (sign option * sign option) option

val cmp_value : rel -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val math_binop :
  binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val set_sign : Zarith_shim.z list -> sign

type 'x compare =
| LT
| EQ
| GT

module type OrderedType =
 sig
  type t

  val compare : t -> t -> t compare

  val eq_dec : t -> t -> bool
 end

module OrderedTypeFacts :
 functor (O:OrderedType) ->
 sig
  module TO :
   sig
    type t = O.t
   end

  module IsTO :
   sig
   end

  module OrderTac :
   sig
   end

  val eq_dec : O.t -> O.t -> bool

  val lt_dec : O.t -> O.t -> bool

  val eqb : O.t -> O.t -> bool
 end

module KeyOrderedType :
 functor (O:OrderedType) ->
 sig
  module MO :
   sig
    module TO :
     sig
      type t = O.t
     end

    module IsTO :
     sig
     end

    module OrderTac :
     sig
     end

    val eq_dec : O.t -> O.t -> bool

    val lt_dec : O.t -> O.t -> bool

    val eqb : O.t -> O.t -> bool
   end
 end

module Raw :
 functor (X:OrderedType) ->
 sig
  module MX :
   sig
    module TO :
     sig
      type t = X.t
     end

    module IsTO :
     sig
     end

    module OrderTac :
     sig
     end

    val eq_dec : X.t -> X.t -> bool

    val lt_dec : X.t -> X.t -> bool

    val eqb : X.t -> X.t -> bool
   end

  module PX :
   sig
    module MO :
     sig
      module TO :
       sig
        type t = X.t
       end

      module IsTO :
       sig
       end

      module OrderTac :
       sig
       end

      val eq_dec : X.t -> X.t -> bool

      val lt_dec : X.t -> X.t -> bool

      val eqb : X.t -> X.t -> bool
     end
   end

  type key = X.t

  type 'elt t = (X.t * 'elt) list

  val empty : 'a1 t

  val is_empty : 'a1 t -> bool

  val mem : key -> 'a1 t -> bool

  val find : key -> 'a1 t -> 'a1 option

  val add : key -> 'a1 -> 'a1 t -> 'a1 t

  val remove : key -> 'a1 t -> 'a1 t

  val elements : 'a1 t -> 'a1 t

  val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2

  val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool

  val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t

  val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t

  val option_cons : key -> 'a1 option -> (key * 'a1) list -> (key * 'a1) list

  val map2_l : ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a3 t

  val map2_r : ('a1 option -> 'a2 option -> 'a3 option) -> 'a2 t -> 'a3 t

  val map2 :
    ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t

  val combine : 'a1 t -> 'a2 t -> ('a1 option * 'a2 option) t

  val fold_right_pair :
    ('a1 -> 'a2 -> 'a3 -> 'a3) -> ('a1 * 'a2) list -> 'a3 -> 'a3

  val map2_alt :
    ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> (key * 'a3)
    list

  val at_least_one :
    'a1 option -> 'a2 option -> ('a1 option * 'a2 option) option

  val at_least_one_then_f :
    ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 option -> 'a2 option ->
    'a3 option
 end

module type Int =
 sig
  type t

  val i2z : t -> Zarith_shim.z

  val _0 : t

  val _1 : t

  val _2 : t

  val _3 : t

  val add : t -> t -> t

  val opp : t -> t

  val sub : t -> t -> t

  val mul : t -> t -> t

  val max : t -> t -> t

  val eqb : t -> t -> bool

  val ltb : t -> t -> bool

  val leb : t -> t -> bool

  val gt_le_dec : t -> t -> bool

  val ge_lt_dec : t -> t -> bool

  val eq_dec : t -> t -> bool
 end

module Z_as_Int :
 sig
  type t = Zarith_shim.z

  val _0 : Zarith_shim.z

  val _1 : Zarith_shim.z

  val _2 : Zarith_shim.z

  val _3 : Zarith_shim.z

  val add : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val opp : Zarith_shim.z -> Zarith_shim.z

  val sub : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val mul : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val max : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val eqb : Zarith_shim.z -> Zarith_shim.z -> bool

  val ltb : Zarith_shim.z -> Zarith_shim.z -> bool

  val leb : Zarith_shim.z -> Zarith_shim.z -> bool

  val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool

  val gt_le_dec : Zarith_shim.z -> Zarith_shim.z -> bool

  val ge_lt_dec : Zarith_shim.z -> Zarith_shim.z -> bool

  val i2z : t -> Zarith_shim.z
 end

module Coq_Raw :
 functor (I:Int) ->
 functor (X:OrderedType) ->
 sig
  type key = X.t

  type 'elt tree =
  | Leaf
  | Node of 'elt tree * key * 'elt * 'elt tree * I.t

  val tree_rect :
    'a2 -> ('a1 tree -> 'a2 -> key -> 'a1 -> 'a1 tree -> 'a2 -> I.t -> 'a2) ->
    'a1 tree -> 'a2

  val tree_rec :
    'a2 -> ('a1 tree -> 'a2 -> key -> 'a1 -> 'a1 tree -> 'a2 -> I.t -> 'a2) ->
    'a1 tree -> 'a2

  val height : 'a1 tree -> I.t

  val cardinal : 'a1 tree -> int

  val empty : 'a1 tree

  val is_empty : 'a1 tree -> bool

  val mem : X.t -> 'a1 tree -> bool

  val find : X.t -> 'a1 tree -> 'a1 option

  val create : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree

  val assert_false : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree

  val bal : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree

  val add : key -> 'a1 -> 'a1 tree -> 'a1 tree

  val remove_min :
    'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree * (key * 'a1)

  val merge : 'a1 tree -> 'a1 tree -> 'a1 tree

  val remove : X.t -> 'a1 tree -> 'a1 tree

  val join : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree

  type 'elt triple = { t_left : 'elt tree; t_opt : 'elt option;
                       t_right : 'elt tree }

  val t_left : 'a1 triple -> 'a1 tree

  val t_opt : 'a1 triple -> 'a1 option

  val t_right : 'a1 triple -> 'a1 tree

  val split : X.t -> 'a1 tree -> 'a1 triple

  val concat : 'a1 tree -> 'a1 tree -> 'a1 tree

  val elements_aux : (key * 'a1) list -> 'a1 tree -> (key * 'a1) list

  val elements : 'a1 tree -> (key * 'a1) list

  val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 tree -> 'a2 -> 'a2

  type 'elt enumeration =
  | End
  | More of key * 'elt * 'elt tree * 'elt enumeration

  val enumeration_rect :
    'a2 -> (key -> 'a1 -> 'a1 tree -> 'a1 enumeration -> 'a2 -> 'a2) -> 'a1
    enumeration -> 'a2

  val enumeration_rec :
    'a2 -> (key -> 'a1 -> 'a1 tree -> 'a1 enumeration -> 'a2 -> 'a2) -> 'a1
    enumeration -> 'a2

  val cons : 'a1 tree -> 'a1 enumeration -> 'a1 enumeration

  val equal_more :
    ('a1 -> 'a1 -> bool) -> X.t -> 'a1 -> ('a1 enumeration -> bool) -> 'a1
    enumeration -> bool

  val equal_cont :
    ('a1 -> 'a1 -> bool) -> 'a1 tree -> ('a1 enumeration -> bool) -> 'a1
    enumeration -> bool

  val equal_end : 'a1 enumeration -> bool

  val equal : ('a1 -> 'a1 -> bool) -> 'a1 tree -> 'a1 tree -> bool

  val map : ('a1 -> 'a2) -> 'a1 tree -> 'a2 tree

  val mapi : (key -> 'a1 -> 'a2) -> 'a1 tree -> 'a2 tree

  val map_option : (key -> 'a1 -> 'a2 option) -> 'a1 tree -> 'a2 tree

  val map2_opt :
    (key -> 'a1 -> 'a2 option -> 'a3 option) -> ('a1 tree -> 'a3 tree) -> ('a2
    tree -> 'a3 tree) -> 'a1 tree -> 'a2 tree -> 'a3 tree

  val map2 :
    ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 tree -> 'a2 tree -> 'a3
    tree

  module Proofs :
   sig
    module MX :
     sig
      module TO :
       sig
        type t = X.t
       end

      module IsTO :
       sig
       end

      module OrderTac :
       sig
       end

      val eq_dec : X.t -> X.t -> bool

      val lt_dec : X.t -> X.t -> bool

      val eqb : X.t -> X.t -> bool
     end

    module PX :
     sig
      module MO :
       sig
        module TO :
         sig
          type t = X.t
         end

        module IsTO :
         sig
         end

        module OrderTac :
         sig
         end

        val eq_dec : X.t -> X.t -> bool

        val lt_dec : X.t -> X.t -> bool

        val eqb : X.t -> X.t -> bool
       end
     end

    module L :
     sig
      module MX :
       sig
        module TO :
         sig
          type t = X.t
         end

        module IsTO :
         sig
         end

        module OrderTac :
         sig
         end

        val eq_dec : X.t -> X.t -> bool

        val lt_dec : X.t -> X.t -> bool

        val eqb : X.t -> X.t -> bool
       end

      module PX :
       sig
        module MO :
         sig
          module TO :
           sig
            type t = X.t
           end

          module IsTO :
           sig
           end

          module OrderTac :
           sig
           end

          val eq_dec : X.t -> X.t -> bool

          val lt_dec : X.t -> X.t -> bool

          val eqb : X.t -> X.t -> bool
         end
       end

      type key = X.t

      type 'elt t = (X.t * 'elt) list

      val empty : 'a1 t

      val is_empty : 'a1 t -> bool

      val mem : key -> 'a1 t -> bool

      val find : key -> 'a1 t -> 'a1 option

      val add : key -> 'a1 -> 'a1 t -> 'a1 t

      val remove : key -> 'a1 t -> 'a1 t

      val elements : 'a1 t -> 'a1 t

      val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2

      val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool

      val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t

      val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t

      val option_cons :
        key -> 'a1 option -> (key * 'a1) list -> (key * 'a1) list

      val map2_l : ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a3 t

      val map2_r : ('a1 option -> 'a2 option -> 'a3 option) -> 'a2 t -> 'a3 t

      val map2 :
        ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t

      val combine : 'a1 t -> 'a2 t -> ('a1 option * 'a2 option) t

      val fold_right_pair :
        ('a1 -> 'a2 -> 'a3 -> 'a3) -> ('a1 * 'a2) list -> 'a3 -> 'a3

      val map2_alt :
        ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t ->
        (key * 'a3) list

      val at_least_one :
        'a1 option -> 'a2 option -> ('a1 option * 'a2 option) option

      val at_least_one_then_f :
        ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 option -> 'a2 option
        -> 'a3 option
     end

    val fold' : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 tree -> 'a2 -> 'a2

    val flatten_e : 'a1 enumeration -> (key * 'a1) list
   end
 end

module IntMake :
 functor (I:Int) ->
 functor (X:OrderedType) ->
 sig
  module E :
   sig
    type t = X.t

    val compare : t -> t -> t compare

    val eq_dec : t -> t -> bool
   end

  module Raw :
   sig
    type key = X.t

    type 'elt tree =
    | Leaf
    | Node of 'elt tree * key * 'elt * 'elt tree * I.t

    val tree_rect :
      'a2 -> ('a1 tree -> 'a2 -> key -> 'a1 -> 'a1 tree -> 'a2 -> I.t -> 'a2)
      -> 'a1 tree -> 'a2

    val tree_rec :
      'a2 -> ('a1 tree -> 'a2 -> key -> 'a1 -> 'a1 tree -> 'a2 -> I.t -> 'a2)
      -> 'a1 tree -> 'a2

    val height : 'a1 tree -> I.t

    val cardinal : 'a1 tree -> int

    val empty : 'a1 tree

    val is_empty : 'a1 tree -> bool

    val mem : X.t -> 'a1 tree -> bool

    val find : X.t -> 'a1 tree -> 'a1 option

    val create : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree

    val assert_false : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree

    val bal : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree

    val add : key -> 'a1 -> 'a1 tree -> 'a1 tree

    val remove_min :
      'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree * (key * 'a1)

    val merge : 'a1 tree -> 'a1 tree -> 'a1 tree

    val remove : X.t -> 'a1 tree -> 'a1 tree

    val join : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree

    type 'elt triple = { t_left : 'elt tree; t_opt : 'elt option;
                         t_right : 'elt tree }

    val t_left : 'a1 triple -> 'a1 tree

    val t_opt : 'a1 triple -> 'a1 option

    val t_right : 'a1 triple -> 'a1 tree

    val split : X.t -> 'a1 tree -> 'a1 triple

    val concat : 'a1 tree -> 'a1 tree -> 'a1 tree

    val elements_aux : (key * 'a1) list -> 'a1 tree -> (key * 'a1) list

    val elements : 'a1 tree -> (key * 'a1) list

    val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 tree -> 'a2 -> 'a2

    type 'elt enumeration =
    | End
    | More of key * 'elt * 'elt tree * 'elt enumeration

    val enumeration_rect :
      'a2 -> (key -> 'a1 -> 'a1 tree -> 'a1 enumeration -> 'a2 -> 'a2) -> 'a1
      enumeration -> 'a2

    val enumeration_rec :
      'a2 -> (key -> 'a1 -> 'a1 tree -> 'a1 enumeration -> 'a2 -> 'a2) -> 'a1
      enumeration -> 'a2

    val cons : 'a1 tree -> 'a1 enumeration -> 'a1 enumeration

    val equal_more :
      ('a1 -> 'a1 -> bool) -> X.t -> 'a1 -> ('a1 enumeration -> bool) -> 'a1
      enumeration -> bool

    val equal_cont :
      ('a1 -> 'a1 -> bool) -> 'a1 tree -> ('a1 enumeration -> bool) -> 'a1
      enumeration -> bool

    val equal_end : 'a1 enumeration -> bool

    val equal : ('a1 -> 'a1 -> bool) -> 'a1 tree -> 'a1 tree -> bool

    val map : ('a1 -> 'a2) -> 'a1 tree -> 'a2 tree

    val mapi : (key -> 'a1 -> 'a2) -> 'a1 tree -> 'a2 tree

    val map_option : (key -> 'a1 -> 'a2 option) -> 'a1 tree -> 'a2 tree

    val map2_opt :
      (key -> 'a1 -> 'a2 option -> 'a3 option) -> ('a1 tree -> 'a3 tree) ->
      ('a2 tree -> 'a3 tree) -> 'a1 tree -> 'a2 tree -> 'a3 tree

    val map2 :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 tree -> 'a2 tree -> 'a3
      tree

    module Proofs :
     sig
      module MX :
       sig
        module TO :
         sig
          type t = X.t
         end

        module IsTO :
         sig
         end

        module OrderTac :
         sig
         end

        val eq_dec : X.t -> X.t -> bool

        val lt_dec : X.t -> X.t -> bool

        val eqb : X.t -> X.t -> bool
       end

      module PX :
       sig
        module MO :
         sig
          module TO :
           sig
            type t = X.t
           end

          module IsTO :
           sig
           end

          module OrderTac :
           sig
           end

          val eq_dec : X.t -> X.t -> bool

          val lt_dec : X.t -> X.t -> bool

          val eqb : X.t -> X.t -> bool
         end
       end

      module L :
       sig
        module MX :
         sig
          module TO :
           sig
            type t = X.t
           end

          module IsTO :
           sig
           end

          module OrderTac :
           sig
           end

          val eq_dec : X.t -> X.t -> bool

          val lt_dec : X.t -> X.t -> bool

          val eqb : X.t -> X.t -> bool
         end

        module PX :
         sig
          module MO :
           sig
            module TO :
             sig
              type t = X.t
             end

            module IsTO :
             sig
             end

            module OrderTac :
             sig
             end

            val eq_dec : X.t -> X.t -> bool

            val lt_dec : X.t -> X.t -> bool

            val eqb : X.t -> X.t -> bool
           end
         end

        type key = X.t

        type 'elt t = (X.t * 'elt) list

        val empty : 'a1 t

        val is_empty : 'a1 t -> bool

        val mem : key -> 'a1 t -> bool

        val find : key -> 'a1 t -> 'a1 option

        val add : key -> 'a1 -> 'a1 t -> 'a1 t

        val remove : key -> 'a1 t -> 'a1 t

        val elements : 'a1 t -> 'a1 t

        val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2

        val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool

        val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t

        val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t

        val option_cons :
          key -> 'a1 option -> (key * 'a1) list -> (key * 'a1) list

        val map2_l :
          ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a3 t

        val map2_r :
          ('a1 option -> 'a2 option -> 'a3 option) -> 'a2 t -> 'a3 t

        val map2 :
          ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t

        val combine : 'a1 t -> 'a2 t -> ('a1 option * 'a2 option) t

        val fold_right_pair :
          ('a1 -> 'a2 -> 'a3 -> 'a3) -> ('a1 * 'a2) list -> 'a3 -> 'a3

        val map2_alt :
          ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t ->
          (key * 'a3) list

        val at_least_one :
          'a1 option -> 'a2 option -> ('a1 option * 'a2 option) option

        val at_least_one_then_f :
          ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 option -> 'a2 option
          -> 'a3 option
       end

      val fold' : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 tree -> 'a2 -> 'a2

      val flatten_e : 'a1 enumeration -> (key * 'a1) list
     end
   end

  type 'elt bst =
    'elt Raw.tree
    (* singleton inductive, whose constructor was Bst *)

  val this : 'a1 bst -> 'a1 Raw.tree

  type 'elt t = 'elt bst

  type key = E.t

  val empty : 'a1 t

  val is_empty : 'a1 t -> bool

  val add : key -> 'a1 -> 'a1 t -> 'a1 t

  val remove : key -> 'a1 t -> 'a1 t

  val mem : key -> 'a1 t -> bool

  val find : key -> 'a1 t -> 'a1 option

  val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t

  val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t

  val map2 :
    ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t

  val elements : 'a1 t -> (key * 'a1) list

  val cardinal : 'a1 t -> int

  val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2

  val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool
 end

module Make :
 functor (X:OrderedType) ->
 sig
  module E :
   sig
    type t = X.t

    val compare : t -> t -> t compare

    val eq_dec : t -> t -> bool
   end

  module Raw :
   sig
    type key = X.t

    type 'elt tree =
    | Leaf
    | Node of 'elt tree * key * 'elt * 'elt tree * Z_as_Int.t

    val tree_rect :
      'a2 -> ('a1 tree -> 'a2 -> key -> 'a1 -> 'a1 tree -> 'a2 -> Z_as_Int.t
      -> 'a2) -> 'a1 tree -> 'a2

    val tree_rec :
      'a2 -> ('a1 tree -> 'a2 -> key -> 'a1 -> 'a1 tree -> 'a2 -> Z_as_Int.t
      -> 'a2) -> 'a1 tree -> 'a2

    val height : 'a1 tree -> Z_as_Int.t

    val cardinal : 'a1 tree -> int

    val empty : 'a1 tree

    val is_empty : 'a1 tree -> bool

    val mem : X.t -> 'a1 tree -> bool

    val find : X.t -> 'a1 tree -> 'a1 option

    val create : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree

    val assert_false : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree

    val bal : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree

    val add : key -> 'a1 -> 'a1 tree -> 'a1 tree

    val remove_min :
      'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree * (key * 'a1)

    val merge : 'a1 tree -> 'a1 tree -> 'a1 tree

    val remove : X.t -> 'a1 tree -> 'a1 tree

    val join : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree

    type 'elt triple = { t_left : 'elt tree; t_opt : 'elt option;
                         t_right : 'elt tree }

    val t_left : 'a1 triple -> 'a1 tree

    val t_opt : 'a1 triple -> 'a1 option

    val t_right : 'a1 triple -> 'a1 tree

    val split : X.t -> 'a1 tree -> 'a1 triple

    val concat : 'a1 tree -> 'a1 tree -> 'a1 tree

    val elements_aux : (key * 'a1) list -> 'a1 tree -> (key * 'a1) list

    val elements : 'a1 tree -> (key * 'a1) list

    val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 tree -> 'a2 -> 'a2

    type 'elt enumeration =
    | End
    | More of key * 'elt * 'elt tree * 'elt enumeration

    val enumeration_rect :
      'a2 -> (key -> 'a1 -> 'a1 tree -> 'a1 enumeration -> 'a2 -> 'a2) -> 'a1
      enumeration -> 'a2

    val enumeration_rec :
      'a2 -> (key -> 'a1 -> 'a1 tree -> 'a1 enumeration -> 'a2 -> 'a2) -> 'a1
      enumeration -> 'a2

    val cons : 'a1 tree -> 'a1 enumeration -> 'a1 enumeration

    val equal_more :
      ('a1 -> 'a1 -> bool) -> X.t -> 'a1 -> ('a1 enumeration -> bool) -> 'a1
      enumeration -> bool

    val equal_cont :
      ('a1 -> 'a1 -> bool) -> 'a1 tree -> ('a1 enumeration -> bool) -> 'a1
      enumeration -> bool

    val equal_end : 'a1 enumeration -> bool

    val equal : ('a1 -> 'a1 -> bool) -> 'a1 tree -> 'a1 tree -> bool

    val map : ('a1 -> 'a2) -> 'a1 tree -> 'a2 tree

    val mapi : (key -> 'a1 -> 'a2) -> 'a1 tree -> 'a2 tree

    val map_option : (key -> 'a1 -> 'a2 option) -> 'a1 tree -> 'a2 tree

    val map2_opt :
      (key -> 'a1 -> 'a2 option -> 'a3 option) -> ('a1 tree -> 'a3 tree) ->
      ('a2 tree -> 'a3 tree) -> 'a1 tree -> 'a2 tree -> 'a3 tree

    val map2 :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 tree -> 'a2 tree -> 'a3
      tree

    module Proofs :
     sig
      module MX :
       sig
        module TO :
         sig
          type t = X.t
         end

        module IsTO :
         sig
         end

        module OrderTac :
         sig
         end

        val eq_dec : X.t -> X.t -> bool

        val lt_dec : X.t -> X.t -> bool

        val eqb : X.t -> X.t -> bool
       end

      module PX :
       sig
        module MO :
         sig
          module TO :
           sig
            type t = X.t
           end

          module IsTO :
           sig
           end

          module OrderTac :
           sig
           end

          val eq_dec : X.t -> X.t -> bool

          val lt_dec : X.t -> X.t -> bool

          val eqb : X.t -> X.t -> bool
         end
       end

      module L :
       sig
        module MX :
         sig
          module TO :
           sig
            type t = X.t
           end

          module IsTO :
           sig
           end

          module OrderTac :
           sig
           end

          val eq_dec : X.t -> X.t -> bool

          val lt_dec : X.t -> X.t -> bool

          val eqb : X.t -> X.t -> bool
         end

        module PX :
         sig
          module MO :
           sig
            module TO :
             sig
              type t = X.t
             end

            module IsTO :
             sig
             end

            module OrderTac :
             sig
             end

            val eq_dec : X.t -> X.t -> bool

            val lt_dec : X.t -> X.t -> bool

            val eqb : X.t -> X.t -> bool
           end
         end

        type key = X.t

        type 'elt t = (X.t * 'elt) list

        val empty : 'a1 t

        val is_empty : 'a1 t -> bool

        val mem : key -> 'a1 t -> bool

        val find : key -> 'a1 t -> 'a1 option

        val add : key -> 'a1 -> 'a1 t -> 'a1 t

        val remove : key -> 'a1 t -> 'a1 t

        val elements : 'a1 t -> 'a1 t

        val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2

        val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool

        val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t

        val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t

        val option_cons :
          key -> 'a1 option -> (key * 'a1) list -> (key * 'a1) list

        val map2_l :
          ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a3 t

        val map2_r :
          ('a1 option -> 'a2 option -> 'a3 option) -> 'a2 t -> 'a3 t

        val map2 :
          ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t

        val combine : 'a1 t -> 'a2 t -> ('a1 option * 'a2 option) t

        val fold_right_pair :
          ('a1 -> 'a2 -> 'a3 -> 'a3) -> ('a1 * 'a2) list -> 'a3 -> 'a3

        val map2_alt :
          ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t ->
          (key * 'a3) list

        val at_least_one :
          'a1 option -> 'a2 option -> ('a1 option * 'a2 option) option

        val at_least_one_then_f :
          ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 option -> 'a2 option
          -> 'a3 option
       end

      val fold' : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 tree -> 'a2 -> 'a2

      val flatten_e : 'a1 enumeration -> (key * 'a1) list
     end
   end

  type 'elt bst =
    'elt Raw.tree
    (* singleton inductive, whose constructor was Bst *)

  val this : 'a1 bst -> 'a1 Raw.tree

  type 'elt t = 'elt bst

  type key = E.t

  val empty : 'a1 t

  val is_empty : 'a1 t -> bool

  val add : key -> 'a1 -> 'a1 t -> 'a1 t

  val remove : key -> 'a1 t -> 'a1 t

  val mem : key -> 'a1 t -> bool

  val find : key -> 'a1 t -> 'a1 option

  val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t

  val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t

  val map2 :
    ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t

  val elements : 'a1 t -> (key * 'a1) list

  val cardinal : 'a1 t -> int

  val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2

  val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool
 end

module Z_as_OT :
 sig
  type t = Zarith_shim.z

  val compare : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z compare

  val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module ZM :
 sig
  module E :
   sig
    type t = Zarith_shim.z

    val compare : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z compare

    val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool
   end

  module Raw :
   sig
    type key = Zarith_shim.z

    type 'elt tree =
    | Leaf
    | Node of 'elt tree * key * 'elt * 'elt tree * Z_as_Int.t

    val tree_rect :
      'a2 -> ('a1 tree -> 'a2 -> key -> 'a1 -> 'a1 tree -> 'a2 -> Z_as_Int.t
      -> 'a2) -> 'a1 tree -> 'a2

    val tree_rec :
      'a2 -> ('a1 tree -> 'a2 -> key -> 'a1 -> 'a1 tree -> 'a2 -> Z_as_Int.t
      -> 'a2) -> 'a1 tree -> 'a2

    val height : 'a1 tree -> Z_as_Int.t

    val cardinal : 'a1 tree -> int

    val empty : 'a1 tree

    val is_empty : 'a1 tree -> bool

    val mem : Zarith_shim.z -> 'a1 tree -> bool

    val find : Zarith_shim.z -> 'a1 tree -> 'a1 option

    val create : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree

    val assert_false : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree

    val bal : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree

    val add : key -> 'a1 -> 'a1 tree -> 'a1 tree

    val remove_min :
      'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree * (key * 'a1)

    val merge : 'a1 tree -> 'a1 tree -> 'a1 tree

    val remove : Zarith_shim.z -> 'a1 tree -> 'a1 tree

    val join : 'a1 tree -> key -> 'a1 -> 'a1 tree -> 'a1 tree

    type 'elt triple = { t_left : 'elt tree; t_opt : 'elt option;
                         t_right : 'elt tree }

    val t_left : 'a1 triple -> 'a1 tree

    val t_opt : 'a1 triple -> 'a1 option

    val t_right : 'a1 triple -> 'a1 tree

    val split : Zarith_shim.z -> 'a1 tree -> 'a1 triple

    val concat : 'a1 tree -> 'a1 tree -> 'a1 tree

    val elements_aux : (key * 'a1) list -> 'a1 tree -> (key * 'a1) list

    val elements : 'a1 tree -> (key * 'a1) list

    val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 tree -> 'a2 -> 'a2

    type 'elt enumeration =
    | End
    | More of key * 'elt * 'elt tree * 'elt enumeration

    val enumeration_rect :
      'a2 -> (key -> 'a1 -> 'a1 tree -> 'a1 enumeration -> 'a2 -> 'a2) -> 'a1
      enumeration -> 'a2

    val enumeration_rec :
      'a2 -> (key -> 'a1 -> 'a1 tree -> 'a1 enumeration -> 'a2 -> 'a2) -> 'a1
      enumeration -> 'a2

    val cons : 'a1 tree -> 'a1 enumeration -> 'a1 enumeration

    val equal_more :
      ('a1 -> 'a1 -> bool) -> Zarith_shim.z -> 'a1 -> ('a1 enumeration ->
      bool) -> 'a1 enumeration -> bool

    val equal_cont :
      ('a1 -> 'a1 -> bool) -> 'a1 tree -> ('a1 enumeration -> bool) -> 'a1
      enumeration -> bool

    val equal_end : 'a1 enumeration -> bool

    val equal : ('a1 -> 'a1 -> bool) -> 'a1 tree -> 'a1 tree -> bool

    val map : ('a1 -> 'a2) -> 'a1 tree -> 'a2 tree

    val mapi : (key -> 'a1 -> 'a2) -> 'a1 tree -> 'a2 tree

    val map_option : (key -> 'a1 -> 'a2 option) -> 'a1 tree -> 'a2 tree

    val map2_opt :
      (key -> 'a1 -> 'a2 option -> 'a3 option) -> ('a1 tree -> 'a3 tree) ->
      ('a2 tree -> 'a3 tree) -> 'a1 tree -> 'a2 tree -> 'a3 tree

    val map2 :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 tree -> 'a2 tree -> 'a3
      tree

    module Proofs :
     sig
      module MX :
       sig
        module TO :
         sig
          type t = Zarith_shim.z
         end

        module IsTO :
         sig
         end

        module OrderTac :
         sig
         end

        val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool

        val lt_dec : Zarith_shim.z -> Zarith_shim.z -> bool

        val eqb : Zarith_shim.z -> Zarith_shim.z -> bool
       end

      module PX :
       sig
        module MO :
         sig
          module TO :
           sig
            type t = Zarith_shim.z
           end

          module IsTO :
           sig
           end

          module OrderTac :
           sig
           end

          val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool

          val lt_dec : Zarith_shim.z -> Zarith_shim.z -> bool

          val eqb : Zarith_shim.z -> Zarith_shim.z -> bool
         end
       end

      module L :
       sig
        module MX :
         sig
          module TO :
           sig
            type t = Zarith_shim.z
           end

          module IsTO :
           sig
           end

          module OrderTac :
           sig
           end

          val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool

          val lt_dec : Zarith_shim.z -> Zarith_shim.z -> bool

          val eqb : Zarith_shim.z -> Zarith_shim.z -> bool
         end

        module PX :
         sig
          module MO :
           sig
            module TO :
             sig
              type t = Zarith_shim.z
             end

            module IsTO :
             sig
             end

            module OrderTac :
             sig
             end

            val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool

            val lt_dec : Zarith_shim.z -> Zarith_shim.z -> bool

            val eqb : Zarith_shim.z -> Zarith_shim.z -> bool
           end
         end

        type key = Zarith_shim.z

        type 'elt t = (Zarith_shim.z * 'elt) list

        val empty : 'a1 t

        val is_empty : 'a1 t -> bool

        val mem : key -> 'a1 t -> bool

        val find : key -> 'a1 t -> 'a1 option

        val add : key -> 'a1 -> 'a1 t -> 'a1 t

        val remove : key -> 'a1 t -> 'a1 t

        val elements : 'a1 t -> 'a1 t

        val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2

        val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool

        val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t

        val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t

        val option_cons :
          key -> 'a1 option -> (key * 'a1) list -> (key * 'a1) list

        val map2_l :
          ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a3 t

        val map2_r :
          ('a1 option -> 'a2 option -> 'a3 option) -> 'a2 t -> 'a3 t

        val map2 :
          ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t

        val combine : 'a1 t -> 'a2 t -> ('a1 option * 'a2 option) t

        val fold_right_pair :
          ('a1 -> 'a2 -> 'a3 -> 'a3) -> ('a1 * 'a2) list -> 'a3 -> 'a3

        val map2_alt :
          ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t ->
          (key * 'a3) list

        val at_least_one :
          'a1 option -> 'a2 option -> ('a1 option * 'a2 option) option

        val at_least_one_then_f :
          ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 option -> 'a2 option
          -> 'a3 option
       end

      val fold' : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 tree -> 'a2 -> 'a2

      val flatten_e : 'a1 enumeration -> (key * 'a1) list
     end
   end

  type 'elt bst =
    'elt Raw.tree
    (* singleton inductive, whose constructor was Bst *)

  val this : 'a1 bst -> 'a1 Raw.tree

  type 'elt t = 'elt bst

  type key = Zarith_shim.z

  val empty : 'a1 t

  val is_empty : 'a1 t -> bool

  val add : key -> 'a1 -> 'a1 t -> 'a1 t

  val remove : key -> 'a1 t -> 'a1 t

  val mem : key -> 'a1 t -> bool

  val find : key -> 'a1 t -> 'a1 option

  val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t

  val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t

  val map2 :
    ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t

  val elements : 'a1 t -> (key * 'a1) list

  val cardinal : 'a1 t -> int

  val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2

  val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool
 end

val sm_find : Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option

type 'v vops = { v_top : 'v; v_join : ('v -> 'v -> 'v);
                 v_narrow : ('v -> 'v -> 'v option);
                 v_is_included : ('v -> 'v -> bool);
                 v_eqb : ('v -> 'v -> bool) }

type var_info = { vi_size : Zarith_shim.z; vi_typ : Zarith_shim.z;
                  vi_tracked : bool; vi_volatile : bool }

type env = (Zarith_shim.z * var_info) list

type offsets = Zarith_shim.z list option

type addr =
| ATopAll
| ATopBases of Zarith_shim.z list
| AMap of (Zarith_shim.z * offsets) list

type sloc = { sl_addr : addr; sl_size : Zarith_shim.z option }

val exact_addr : addr -> bool

val is_zero_offsets : offsets -> bool

val size_eqb : Zarith_shim.z option -> Zarith_shim.z -> bool

val covers_base :
  env -> Zarith_shim.z -> offsets -> Zarith_shim.z option -> Zarith_shim.z ->
  bool

type 'v state = 'v ZM.t

val sm_top : 'a1 state

val sm_bindings : 'a1 state -> (Zarith_shim.z * 'a1) list

val sm_of_list : (Zarith_shim.z * 'a1) list -> 'a1 state

val add_renamed :
  (Zarith_shim.z -> Zarith_shim.z) -> (Zarith_shim.z * 'a1) list -> 'a1 state
  -> 'a1 state

val find_or_top : 'a1 vops -> Zarith_shim.z -> 'a1 state -> 'a1

val store_canon : 'a1 vops -> Zarith_shim.z -> 'a1 -> 'a1 state -> 'a1 state

val add_base :
  'a1 vops -> env -> Zarith_shim.z option -> Zarith_shim.z -> bool -> 'a1 ->
  'a1 state -> (Zarith_shim.z * offsets) -> 'a1 state

val remove_bases : Zarith_shim.z list -> 'a1 state -> 'a1 state

val sm_add :
  'a1 vops -> env -> sloc -> Zarith_shim.z -> 'a1 -> 'a1 state -> 'a1 state

val find_base :
  'a1 vops -> env -> Zarith_shim.z option -> Zarith_shim.z -> 'a1 state -> 'a1
  option -> (Zarith_shim.z * offsets) -> 'a1 option

val sm_find_loc : 'a1 vops -> env -> sloc -> Zarith_shim.z -> 'a1 state -> 'a1

val sm_remove_loc : sloc -> 'a1 state -> 'a1 state option

val sm_remove_loc_fixed : sloc -> 'a1 state -> 'a1 state

val sm_remove_variables : Zarith_shim.z list -> 'a1 state -> 'a1 state

val join_opt : 'a1 vops -> 'a1 option -> 'a1 option -> 'a1 option

val sm_join : 'a1 vops -> 'a1 state -> 'a1 state -> 'a1 state

val sm_is_included : 'a1 vops -> 'a1 state -> 'a1 state -> bool

val narrow_step :
  'a1 vops -> 'a1 state -> 'a1 state option -> (Zarith_shim.z * 'a1) -> 'a1
  state option

val sm_narrow : 'a1 vops -> 'a1 state -> 'a1 state -> 'a1 state option

type subst = (Zarith_shim.z * Zarith_shim.z) list

val subst_key : subst -> Zarith_shim.z -> Zarith_shim.z

val in_dom : Zarith_shim.z -> subst -> bool

val replace_key : subst -> 'a1 state -> 'a1 state option

val revert_subst : subst -> subst

val sm_start_recursive_call :
  Zarith_shim.z list -> subst -> 'a1 state -> 'a1 state option

val inter_step : 'a1 state -> 'a1 state -> Zarith_shim.z -> 'a1 state

val sm_inter_with_shape : Zarith_shim.z list -> 'a1 state -> 'a1 state

val sm_disjoint_union : 'a1 state -> 'a1 state -> 'a1 state option

val sm_finalize_recursive_call :
  Zarith_shim.z list -> subst -> 'a1 state -> 'a1 state -> 'a1 state option

val sm_overwrite : Zarith_shim.z list -> 'a1 state -> 'a1 state -> 'a1 state

val sm_reuse : Zarith_shim.z list -> 'a1 state -> 'a1 state -> 'a1 state

val sign_vops : sign vops

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

val itv_is_bottom : int_intervals -> bool

val insert_itv :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_of_list : (Zarith_shim.z * Zarith_shim.z) list -> int_intervals

val itv_contained_in_list :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  bool

val itv_list_included :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val itv_is_included : int_intervals -> int_intervals -> bool

val itv_list_union :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_join : int_intervals -> int_intervals -> int_intervals

val intersect_one :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_list_inter :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_narrow : int_intervals -> int_intervals -> int_intervals

val diff_one :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_list_diff :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_diff : int_intervals -> int_intervals -> int_intervals

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

val bs_memb : base_id0 -> base_set0 -> bool

val am_find : Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option

val am_filter_map :
  (Zarith_shim.z -> 'a1 -> 'a2 option) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list

val am_filter :
  (Zarith_shim.z -> 'a1 -> bool) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a1) list

val opt_cons :
  Zarith_shim.z -> 'a1 option -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a1) list

val am_merge :
  (Zarith_shim.z -> 'a1 -> 'a2 -> 'a3 option) -> (Zarith_shim.z -> 'a1 -> 'a3
  option) -> (Zarith_shim.z -> 'a2 -> 'a3 option) -> (Zarith_shim.z * 'a1)
  list -> (Zarith_shim.z * 'a2) list -> (Zarith_shim.z * 'a3) list

val am_forall2 :
  (Zarith_shim.z -> 'a1 -> 'a2 -> bool) -> (Zarith_shim.z -> 'a1 -> bool) ->
  (Zarith_shim.z -> 'a2 -> bool) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list -> bool

type zone =
| ZTop of base_set0 * origin0
| ZMap of (base_id0 * int_intervals) list

val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list

val ls_union : Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val ls_inter : Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val ls_filter :
  (Zarith_shim.z -> bool) -> Zarith_shim.z list -> Zarith_shim.z list

val bs_union : base_set0 -> base_set0 -> base_set0

val bs_inter : base_set0 -> base_set0 -> base_set0

val bs_included : base_set0 -> base_set0 -> bool

val itv_nonbot : int_intervals -> int_intervals option

val z_bottom : zone

val z_top : zone

val z_inject : base_id0 -> int_intervals -> zone

val z_mem_base : base_id0 -> zone -> bool

val z_is_included : zone -> zone -> bool

val z_join_map :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
  (base_id0 * int_intervals) list

val z_join : zone -> zone -> zone

val z_narrow_map :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
  (base_id0 * int_intervals) list

val z_narrow : zone -> zone -> zone

val z_diff_map :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
  (base_id0 * int_intervals) list

val z_diff : zone -> zone -> zone

val z_filter_base : (base_id0 -> bool) -> zone -> zone

val z_link : zone -> zone -> zone

type inout = { over_outputs : zone; over_inputs : zone; under_outputs : 
               zone; operational_inputs : zone }

val io_empty : inout

val io_top : inout

val io_join : inout -> inout -> inout

val io_narrow : inout -> inout -> inout

val io_is_included : inout -> inout -> bool

val catenate : inout -> inout -> inout

val effects_assume : zone -> inout

val effects_assign : zone -> zone -> bool -> inout

val io_remove_variables : Zarith_shim.z list -> inout -> inout

val io_assign : zone -> zone -> bool -> inout -> inout

val io_assume : zone -> inout -> inout

val io_finalize_call_upstream : inout -> inout -> inout

val z_rename_over : (Zarith_shim.z -> Zarith_shim.z) -> zone -> zone

val z_rename_under : (Zarith_shim.z -> Zarith_shim.z) -> zone -> zone

val io_rename : (Zarith_shim.z -> Zarith_shim.z) -> inout -> inout

val io_finalize_call_fixed :
  zone -> (Zarith_shim.z -> Zarith_shim.z) option -> inout -> inout -> inout

val io_entry_state_upstream : inout list -> inout

val io_entry_state_fixed : inout list -> inout

type constant =
| CInt of Zarith_shim.z * Zarith_shim.z
| CReal of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z option
| COther of Zarith_shim.z

type unop =
| UNeg
| UBNot
| ULNot

type binop0 =
| BPlus
| BMinus
| BMult0
| BOtherOp of Zarith_shim.z

type exp =
| EConst of constant
| ELval of lval
| EUnOp of unop * exp
| EBinOp of binop0 * exp * exp
| ECast of Zarith_shim.z * exp
| EAddrOf of lval
| EStartOf of lval
and lval =
| LVar of Zarith_shim.z
| LMem of exp
| LIndex of lval * exp

val pow52 : Zarith_shim.z

val sign_bit64 : Zarith_shim.z

val is_nan_bits : Zarith_shim.z -> bool

val is_zero_bits : Zarith_shim.z -> bool

val float_eq_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val float_eq_fixed : Zarith_shim.z -> Zarith_shim.z -> bool

val opt_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool

val const_eqb :
  (Zarith_shim.z -> Zarith_shim.z -> bool) -> constant -> constant -> bool

val unop_eqb : unop -> unop -> bool

val binop_eqb : binop0 -> binop0 -> bool

val exp_eqb : (Zarith_shim.z -> Zarith_shim.z -> bool) -> exp -> exp -> bool

val lval_eqb :
  (Zarith_shim.z -> Zarith_shim.z -> bool) -> lval -> lval -> bool

val exp_eqb_upstream : exp -> exp -> bool

val exp_eqb_fixed : exp -> exp -> bool

val lval_eqb_upstream : lval -> lval -> bool

val lval_eqb_fixed : lval -> lval -> bool

val hashcons : (exp -> exp -> bool) -> exp list -> exp -> exp list * exp

val hashcons_upstream : exp list -> exp -> exp list * exp

val hashcons_fixed : exp list -> exp -> exp list * exp

val syntactic_lvalues : exp -> lval list * lval list

type kill_type =
| Modified
| Deleted

val replace :
  (lval -> lval -> bool) -> kill_type -> lval -> exp -> exp -> exp option

val replace_upstream : kill_type -> lval -> exp -> exp -> exp option

val replace_fixed : kill_type -> lval -> exp -> exp -> exp option

val api_sign : bool -> bool -> bool -> sign

val api_sign_flags : sign -> bool * (bool * bool)

val api_sign_top : sign

val api_sign_join : sign -> sign -> sign

val api_sign_narrow : sign -> sign -> sign option

val api_sign_is_included : sign -> sign -> bool

val api_sign_eqb : sign -> sign -> bool

val api_inject_int : Zarith_shim.z -> sign

val api_neg_unop : sign -> sign

val api_bitwise_not : bool -> Zarith_shim.z -> sign -> sign

val api_logical_not : sign -> sign

val api_plus : sign -> sign -> sign

val api_mul : sign -> sign -> sign

val api_cdiv : sign -> sign -> sign

val api_cmod : sign -> sign -> sign

val api_bitwise_and : sign -> sign -> sign

val api_bitwise_or : sign -> sign -> sign

val api_bitwise_xor : sign -> sign -> sign

val api_logical_and : sign -> sign -> sign

val api_logical_or : sign -> sign -> sign

val binop_of_code : Zarith_shim.z -> binop

val api_forward_binop : Zarith_shim.z -> sign -> sign -> sign option

val api_math_binop :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_rewrap_integer : Zarith_shim.z -> bool -> sign -> sign

val api_wrap : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z

val api_forward_cast :
  Zarith_shim.z -> bool -> Zarith_shim.z -> bool -> sign -> sign

val api_assume_non_zero : sign -> Zarith_shim.z * sign

val rel_of_code : Zarith_shim.z -> rel

val api_backward_comp_right :
  Zarith_shim.z -> sign -> sign -> sign option option

val api_backward_binop :
  Zarith_shim.z -> sign -> sign -> sign -> (sign option * sign option) option

val api_cmp_value :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_sign_of_ints : Zarith_shim.z list -> sign

val api_reduce_with_ints : Zarith_shim.z list -> sign -> sign option

val api_sign_mem : sign -> Zarith_shim.z -> bool

val api_var_info : Zarith_shim.z -> Zarith_shim.z -> bool -> bool -> var_info

val api_loc_map :
  (Zarith_shim.z * Zarith_shim.z list option) list -> Zarith_shim.z option ->
  sloc

val api_loc_garbled : Zarith_shim.z list -> Zarith_shim.z option -> sloc

val api_loc_top : Zarith_shim.z option -> sloc

val api_sm_top : sign state

val api_sm_add :
  env -> sloc -> Zarith_shim.z -> sign -> sign state -> sign state

val api_sm_find : env -> sloc -> Zarith_shim.z -> sign state -> sign

val api_sm_binding : Zarith_shim.z -> sign state -> sign option

val api_sm_bindings : sign state -> (Zarith_shim.z * sign) list

val api_sm_of_list : (Zarith_shim.z * sign) list -> sign state

val api_sm_remove_upstream : sloc -> sign state -> sign state option

val api_sm_remove : sloc -> sign state -> sign state

val api_sm_remove_variables : Zarith_shim.z list -> sign state -> sign state

val api_sm_join : sign state -> sign state -> sign state

val api_sm_is_included : sign state -> sign state -> bool

val api_sm_narrow : sign state -> sign state -> sign state option

val api_sm_reuse :
  Zarith_shim.z list -> sign state -> sign state -> sign state

val api_sm_start_recursive_call :
  Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z) list -> sign state ->
  sign state option

val api_sm_finalize_recursive_call :
  Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z) list -> sign state ->
  sign state -> sign state option

val api_zone_bottom : zone

val api_zone_top : zone

val api_zone_var : Zarith_shim.z -> zone

val api_zone_join : zone -> zone -> zone

val api_zone_mem_base : Zarith_shim.z -> zone -> bool

val api_zone_is_included : zone -> zone -> bool

val api_io : zone -> zone -> zone -> zone -> inout

val api_io_view : inout -> zone * (zone * (zone * zone))

val api_io_empty : inout

val api_io_top : inout

val api_io_join : inout -> inout -> inout

val api_io_narrow : inout -> inout -> inout

val api_io_is_included : inout -> inout -> bool

val api_catenate : inout -> inout -> inout

val api_io_assign : zone -> zone -> bool -> inout -> inout

val api_io_assume : zone -> inout -> inout

val api_io_remove_variables : Zarith_shim.z list -> inout -> inout

val api_io_finalize_call_upstream : inout -> inout -> inout

val api_io_finalize_call :
  zone -> (Zarith_shim.z * Zarith_shim.z) list -> inout -> inout -> inout

val api_io_entry_state_upstream : inout list -> inout

val api_io_entry_state : inout list -> inout

val api_ecint : Zarith_shim.z -> Zarith_shim.z -> exp

val api_ecreal : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option -> exp

val api_evar : Zarith_shim.z -> exp

val api_emul : exp -> exp -> exp

val api_eplus : exp -> exp -> exp

val api_eaddrof_var : Zarith_shim.z -> exp

val api_eindex_var : Zarith_shim.z -> exp -> exp

val api_float_eq_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val api_exp_eqb_upstream : exp -> exp -> bool

val api_exp_eqb : exp -> exp -> bool

val api_hashcons_upstream : exp list -> exp -> exp list * exp

val api_hashcons : exp list -> exp -> exp list * exp

val api_replace_upstream : bool -> Zarith_shim.z -> exp -> exp -> exp option

val api_replace : bool -> Zarith_shim.z -> exp -> exp -> exp option

val api_syntactic_read_count : exp -> int

val api_syntactic_addr_count : exp -> int
