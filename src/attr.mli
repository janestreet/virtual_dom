open! Js_of_ocaml
open Core

(** This type covers both properties and attributes, despite the name. *)
type t

(** [create name value] creates a simple string-only attribute *)
val create : ?here:Stdlib.Lexing.position -> string -> string -> t

(** [create_float name float] creates a simple float-only attribute *)
val create_float : ?here:Stdlib.Lexing.position -> string -> float -> t

(** [create_js_string name value] creates a simple attribute using a js_string *)
val create_js_string : ?here:Stdlib.Lexing.position -> string -> Js.js_string Js.t -> t

(** [string_property name value] creates a simple string-only property *)
val string_property : ?here:Stdlib.Lexing.position -> string -> string -> t

(** [bool_property name value] creates a simple bool-only property *)
val bool_property : ?here:Stdlib.Lexing.position -> string -> bool -> t

(** [property name value] creates a property with a generic value *)
val property : ?here:Stdlib.Lexing.position -> string -> Js.Unsafe.any -> t

(** This function does not affect hooks, styles, classes, or [on_*] handlers, since
    warnings due to merging those can be avoided. It allows disabling warnings for
    attributes that are unmergeable. Note that no merging behavior is changed by this
    function - it only changes whether warnings are emitted.

    Example: If [href] is already on a node, then adding a
    [suppress_merge_warning (href input)] attribute to the node will not trigger a
    warning. However, adding another [href] which does not use [suppress_merge_warnings]
    to the node will again emit a warning. In other words, this function only suppresses
    warnings for an instance of an attribute, not all attributes of the same type. *)
val suppress_merge_warnings : t -> t

(** Hooks with the same [name] will be merged (via [Input.combine]) if they come from the
    same [Hooks.t], or the first will be dropped if they come from different [Hooks.t]s. *)
val create_hook : string -> Hooks.t -> t

(** [of_opt attr] returns the underlying Attr.t for a Some, and Attr.empty for a None *)
val of_opt : t option -> t

(** [many] merges several attributes into one. It merges hooks, on_* event handlers,
    classes, and styles.

    - Hooks get merged via their [Input.combine] function
    - All handlers get run in the order they appear
    - The set of classes is unioned
    - Styles are merged via concatenation *)
val many : t list -> t

(** The lazily-generated attr will only be forced when it's used by a vdom node. *)
val lazy_ : t Lazy.t -> t

(** Like [many], except instead of merging attributes of the same type, it takes the last
    one. Don't use this function - use [many] instead. *)
val many_without_merge : ?here:Stdlib.Lexing.position -> t list -> t

(** Equivalent to [many []]. It adds no attributes to the DOM. *)
val empty : t

(** Equivalent to [combine] *)
val ( @ ) : t -> t -> t

(** Equivalent to [many [x; y]] *)
val combine : t -> t -> t

val autofocus : ?here:Stdlib.Lexing.position -> bool -> t
val checked : t
val checked_prop : ?here:Stdlib.Lexing.position -> bool -> t
val class_ : string -> t
val classes : string list -> t
val classes' : Set.M(String).t -> t
val disabled : t

(** [disabled'] returns [disabled] if the input is [true], and [empty] if false. *)
val disabled' : bool -> t

val inert : t
val allow : ?here:Stdlib.Lexing.position -> string -> t
val for_ : ?here:Stdlib.Lexing.position -> string -> t
val label : ?here:Stdlib.Lexing.position -> string -> t
val href : ?here:Stdlib.Lexing.position -> string -> t
val rel : ?here:Stdlib.Lexing.position -> string -> t
val target : ?here:Stdlib.Lexing.position -> string -> t
val id : ?here:Stdlib.Lexing.position -> string -> t
val name : ?here:Stdlib.Lexing.position -> string -> t
val placeholder : ?here:Stdlib.Lexing.position -> string -> t
val role : ?here:Stdlib.Lexing.position -> string -> t
val selected : t
val hidden : t
val readonly : t
val style : Css_gen.t -> t
val min : ?here:Stdlib.Lexing.position -> float -> t
val max : ?here:Stdlib.Lexing.position -> float -> t
val step : ?here:Stdlib.Lexing.position -> float -> t
val min_date : ?here:Stdlib.Lexing.position -> Date.t -> t
val max_date : ?here:Stdlib.Lexing.position -> Date.t -> t

(** Sets the min time of a datetime-local picker to any time in the specified date. This
    function receives a [Date.t] instead of a [Time_ns.t] because the browser doesn't
    actually limit the time part of a datetime-local picker, even if a time is specified. *)
val min_date_time : ?here:Stdlib.Lexing.position -> Date.t -> t

(** Similar to [min_date_time], but sets the maximum instead. *)
val max_date_time : ?here:Stdlib.Lexing.position -> Date.t -> t

val colspan : ?here:Stdlib.Lexing.position -> int -> t
val rowspan : ?here:Stdlib.Lexing.position -> int -> t
val draggable : ?here:Stdlib.Lexing.position -> bool -> t
val tabindex : ?here:Stdlib.Lexing.position -> int -> t
val type_ : ?here:Stdlib.Lexing.position -> string -> t

(* The following 2 attributes apply only to TextAreas. *)
val rows : ?here:Stdlib.Lexing.position -> int -> t
val cols : ?here:Stdlib.Lexing.position -> int -> t

(** Set the component value as a property. *)
val value : ?here:Stdlib.Lexing.position -> string -> t

(** [value_attr] is the attribute version of [value_prop]. For input-like nodes the value
    will not be synced once the user has edited the input.

    There are two situations where you might want [value_attr] over [value]:
    1. You intentially want [value_attr] to not update the input once it's "dirty":
       https://html.spec.whatwg.org/multipage/input.html#the-input-element

    2. You need a query selector that targets the node via an attribute:
       https://www.w3.org/TR/selectors-4/#attribute-selectors *)
val value_attr : ?here:Stdlib.Lexing.position -> string -> t

val title : ?here:Stdlib.Lexing.position -> string -> t
val alt : ?here:Stdlib.Lexing.position -> string -> t
val src : ?here:Stdlib.Lexing.position -> string -> t
val open_ : t
val start : ?here:Stdlib.Lexing.position -> int -> t

module Unmerged_warning_mode : sig
  (** Controls whether [to_raw] should print warning messages when one attribute overrides
      another of the same name (for example, if there are two [title] attributes, the
      second will end up in the result, and a warning will be emitted).

      If an application never emits any warnings, it is probably safe to always use good
      merge semantics (that is, use [many] or [@] to combine lists of attributes) for
      everything. *)
  type t =
    | No_warnings
    | All_warnings
    | Stop_after_quota of int

  (** Defaults to [Stop_after_quota 100] *)
  val current : t ref

  module For_testing : sig
    val reset_warning_count : unit -> unit
  end
end

val to_raw : t -> Raw.Attrs.t
val on_focus : (Browser_types.focus_event Js.t -> unit Effect.t) -> t
val on_blur : (Browser_types.focus_event Js.t -> unit Effect.t) -> t
val on_focusin : (Browser_types.focus_event Js.t -> unit Effect.t) -> t
val on_focusout : (Browser_types.focus_event Js.t -> unit Effect.t) -> t

(** [on_input] fires every time the input changes, i.e., whenever a key is pressed in the
    input field. The current contents are returned as an OCaml string as a convenience *)
val on_input : (Browser_types.input_event Js.t -> string -> unit Effect.t) -> t

(** [on_change] fires when the input is complete, i.e., when enter is pressed in the input
    field or the input field loses focus. The current contents are returned as an OCaml
    string as a convenience *)
val on_change : (Browser_types.event Js.t -> string -> unit Effect.t) -> t

(** [on_file_input] is like [on_input] but for file picker input elements (i.e.
    [type=file]). Instead of passing the value of the input as a string, the list of
    selected files is passed.

    See Vdom_input_widgets.File_select, or, if you are a bonsai user,
    Bonsai_web_form.Elements.File_select, for a convenient API that wraps this. *)
val on_file_input
  :  (Browser_types.event Js.t -> Browser_types.file_list Js.t option -> unit Effect.t)
  -> t

val on_cancel : (Browser_types.event Js.t -> unit Effect.t) -> t
val on_click : (Browser_types.pointer_event Js.t -> unit Effect.t) -> t
val on_toggle : (Browser_types.toggle_event Js.t -> unit Effect.t) -> t
val on_close : (Browser_types.event Js.t -> unit Effect.t) -> t
val on_contextmenu : (Browser_types.pointer_event Js.t -> unit Effect.t) -> t
val on_double_click : (Browser_types.mouse_event Js.t -> unit Effect.t) -> t
val on_drag : (Browser_types.drag_event Js.t -> unit Effect.t) -> t
val on_dragstart : (Browser_types.drag_event Js.t -> unit Effect.t) -> t
val on_dragend : (Browser_types.drag_event Js.t -> unit Effect.t) -> t
val on_dragenter : (Browser_types.drag_event Js.t -> unit Effect.t) -> t
val on_dragleave : (Browser_types.drag_event Js.t -> unit Effect.t) -> t
val on_dragover : (Browser_types.drag_event Js.t -> unit Effect.t) -> t
val on_drop : (Browser_types.drag_event Js.t -> unit Effect.t) -> t
val on_mousemove : (Browser_types.mouse_event Js.t -> unit Effect.t) -> t
val on_mouseup : (Browser_types.mouse_event Js.t -> unit Effect.t) -> t
val on_mousedown : (Browser_types.mouse_event Js.t -> unit Effect.t) -> t
val on_mouseenter : (Browser_types.mouse_event Js.t -> unit Effect.t) -> t
val on_mouseleave : (Browser_types.mouse_event Js.t -> unit Effect.t) -> t
val on_mouseover : (Browser_types.mouse_event Js.t -> unit Effect.t) -> t
val on_mouseout : (Browser_types.mouse_event Js.t -> unit Effect.t) -> t
val on_keyup : (Browser_types.keyboard_event Js.t -> unit Effect.t) -> t
val on_keypress : (Browser_types.keyboard_event Js.t -> unit Effect.t) -> t
val on_keydown : (Browser_types.keyboard_event Js.t -> unit Effect.t) -> t
val on_scroll : (Browser_types.event Js.t -> unit Effect.t) -> t
val on_load : (Browser_types.event Js.t -> unit Effect.t) -> t
val on_error : (Browser_types.event Js.t -> unit Effect.t) -> t
val on_submit : (Browser_types.submit_event Js.t -> unit Effect.t) -> t
val on_pointerdown : (Browser_types.pointer_event Js.t -> unit Effect.t) -> t
val on_pointerup : (Browser_types.pointer_event Js.t -> unit Effect.t) -> t
val on_pointermove : (Browser_types.pointer_event Js.t -> unit Effect.t) -> t
val on_pointercancel : (Browser_types.pointer_event Js.t -> unit Effect.t) -> t
val on_pointerleave : (Browser_types.pointer_event Js.t -> unit Effect.t) -> t
val on_pointerenter : (Browser_types.pointer_event Js.t -> unit Effect.t) -> t
val on_mousewheel : (Browser_types.event Js.t -> unit Effect.t) -> t
val on_wheel : (Browser_types.wheel_event Js.t -> unit Effect.t) -> t
val on_copy : (Browser_types.clipboard_event Js.t -> unit Effect.t) -> t
val on_cut : (Browser_types.clipboard_event Js.t -> unit Effect.t) -> t
val on_paste : (Browser_types.clipboard_event Js.t -> unit Effect.t) -> t
val on_reset : (Browser_types.event Js.t -> unit Effect.t) -> t
val on_animationend : (Browser_types.animation_event Js.t -> unit Effect.t) -> t
val on_auxclick : (Browser_types.mouse_event Js.t -> unit Effect.t) -> t

(* Older Js_of_ocaml implementations of the handlers *)
val on_focus_js_of_ocaml : (Dom_html.focusEvent Js.t -> unit Effect.t) -> t
val on_blur_js_of_ocaml : (Dom_html.focusEvent Js.t -> unit Effect.t) -> t
val on_focusin_js_of_ocaml : (Dom_html.focusEvent Js.t -> unit Effect.t) -> t
val on_focusout_js_of_ocaml : (Dom_html.focusEvent Js.t -> unit Effect.t) -> t

(** [on_input] fires every time the input changes, i.e., whenever a key is pressed in the
    input field. The current contents are returned as an OCaml string as a convenience *)
val on_input_js_of_ocaml : (Dom_html.event Js.t -> string -> unit Effect.t) -> t

(** [on_change] fires when the input is complete, i.e., when enter is pressed in the input
    field or the input field loses focus. The current contents are returned as an OCaml
    string as a convenience *)
val on_change_js_of_ocaml : (Dom_html.event Js.t -> string -> unit Effect.t) -> t

(** [on_file_input] is like [on_input] but for file picker input elements (i.e.
    [type=file]). Instead of passing the value of the input as a string, the list of
    selected files is passed.

    See Vdom_input_widgets.File_select, or, if you are a bonsai user,
    Bonsai_web_ui_form.Elements.File_select, for a convenient API that wraps this. *)
val on_file_input_js_of_ocaml
  :  (Dom_html.event Js.t -> File.fileList Js.t -> unit Effect.t)
  -> t

val on_cancel_js_of_ocaml : (Dom_html.event Js.t -> unit Effect.t) -> t
val on_click_js_of_ocaml : (Dom_html.mouseEvent Js.t -> unit Effect.t) -> t
val on_toggle_js_of_ocaml : (Dom_html.event Js.t -> unit Effect.t) -> t
val on_close_js_of_ocaml : (Dom_html.event Js.t -> unit Effect.t) -> t
val on_contextmenu_js_of_ocaml : (Dom_html.mouseEvent Js.t -> unit Effect.t) -> t
val on_double_click_js_of_ocaml : (Dom_html.mouseEvent Js.t -> unit Effect.t) -> t
val on_drag_js_of_ocaml : (Dom_html.dragEvent Js.t -> unit Effect.t) -> t
val on_dragstart_js_of_ocaml : (Dom_html.dragEvent Js.t -> unit Effect.t) -> t
val on_dragend_js_of_ocaml : (Dom_html.dragEvent Js.t -> unit Effect.t) -> t
val on_dragenter_js_of_ocaml : (Dom_html.dragEvent Js.t -> unit Effect.t) -> t
val on_dragleave_js_of_ocaml : (Dom_html.dragEvent Js.t -> unit Effect.t) -> t
val on_dragover_js_of_ocaml : (Dom_html.dragEvent Js.t -> unit Effect.t) -> t
val on_drop_js_of_ocaml : (Dom_html.dragEvent Js.t -> unit Effect.t) -> t
val on_mousemove_js_of_ocaml : (Dom_html.mouseEvent Js.t -> unit Effect.t) -> t
val on_mouseup_js_of_ocaml : (Dom_html.mouseEvent Js.t -> unit Effect.t) -> t
val on_mousedown_js_of_ocaml : (Dom_html.mouseEvent Js.t -> unit Effect.t) -> t
val on_mouseenter_js_of_ocaml : (Dom_html.mouseEvent Js.t -> unit Effect.t) -> t
val on_mouseleave_js_of_ocaml : (Dom_html.mouseEvent Js.t -> unit Effect.t) -> t
val on_mouseover_js_of_ocaml : (Dom_html.mouseEvent Js.t -> unit Effect.t) -> t
val on_mouseout_js_of_ocaml : (Dom_html.mouseEvent Js.t -> unit Effect.t) -> t
val on_keyup_js_of_ocaml : (Dom_html.keyboardEvent Js.t -> unit Effect.t) -> t
val on_keypress_js_of_ocaml : (Dom_html.keyboardEvent Js.t -> unit Effect.t) -> t
val on_keydown_js_of_ocaml : (Dom_html.keyboardEvent Js.t -> unit Effect.t) -> t
val on_scroll_js_of_ocaml : (Dom_html.event Js.t -> unit Effect.t) -> t
val on_load_js_of_ocaml : (Dom_html.event Js.t -> unit Effect.t) -> t
val on_error_js_of_ocaml : (Dom_html.event Js.t -> unit Effect.t) -> t
val on_submit_js_of_ocaml : (Dom_html.submitEvent Js.t -> unit Effect.t) -> t
val on_pointerdown_js_of_ocaml : (Dom_html.pointerEvent Js.t -> unit Effect.t) -> t
val on_pointerup_js_of_ocaml : (Dom_html.pointerEvent Js.t -> unit Effect.t) -> t
val on_pointermove_js_of_ocaml : (Dom_html.pointerEvent Js.t -> unit Effect.t) -> t
val on_pointercancel_js_of_ocaml : (Dom_html.pointerEvent Js.t -> unit Effect.t) -> t
val on_pointerleave_js_of_ocaml : (Dom_html.pointerEvent Js.t -> unit Effect.t) -> t
val on_pointerenter_js_of_ocaml : (Dom_html.pointerEvent Js.t -> unit Effect.t) -> t
val on_mousewheel_js_of_ocaml : (Dom_html.mousewheelEvent Js.t -> unit Effect.t) -> t
val on_wheel_js_of_ocaml : (Dom_html.wheelEvent Js.t -> unit Effect.t) -> t
val on_copy_js_of_ocaml : (Dom_html.clipboardEvent Js.t -> unit Effect.t) -> t
val on_cut_js_of_ocaml : (Dom_html.clipboardEvent Js.t -> unit Effect.t) -> t
val on_paste_js_of_ocaml : (Dom_html.clipboardEvent Js.t -> unit Effect.t) -> t
val on_reset_js_of_ocaml : (Dom_html.event Js.t -> unit Effect.t) -> t
val on_animationend_js_of_ocaml : (Dom_html.animationEvent Js.t -> unit Effect.t) -> t
val on_auxclick_js_of_ocaml : (Dom_html.mouseEvent Js.t -> unit Effect.t) -> t

(** Sets a css named variable on the element. The "--" prefix is added by this function:
    [css_var ~name:"foo" "red"] is equivalent to the css [--foo: red]. *)
val css_var : name:string -> string -> t

(** Like [css_var] but doesn't prepend [--]:

    [css_var' ~name:"--foo" "red"] is equivalent to the css [--foo: red].

    If you forget to add the [--] to the front of the string this will return an error *)
val css_var' : name:string -> string -> t Or_error.t

(** For ppx use only *)
val __css_vars_no_kebabs : (string * string) list -> t

module Multi : sig
  (** A collection of CSS attributes. *)

  type attr := t
  type t = attr list

  (** [merge_classes_and_styles] groups together the class attributes and style attributes
      from the given list into a single style and class attribute, e.g.:

      [ class="foo"; style="color:blue"; class="bar"; id="id"; style="margin:30px;" ]

      becomes

      [ class="foo bar"; style="color:blue; margin:30px;"; id="id" ] *)
  val merge_classes_and_styles : ?here:Stdlib.Lexing.position -> t -> t

  (** If there is no style attribute the empty Css_gen.t will be passed to f. Most of the
      time you probably want to use add_style instead. *)
  val map_style : ?here:Stdlib.Lexing.position -> t -> f:(Css_gen.t -> Css_gen.t) -> t

  val add_style : t -> Css_gen.t -> t
  val add_class : ?here:Stdlib.Lexing.position -> t -> string -> t
end

module Always_focus_hook : sig
  (* CONSIDER USING [Bonsai_web.Effect.Focus.*] functions *)

  (* This hook always causes the element to which it is attached to become focused when
     the element is attached to the DOM. This may behave unpredictably, since elements
     which are moved from one part of a page may be removed and re-inserted from the DOM,
     thus causing this attribute to steal back focus *)
  val attr : [ `Read_the_docs__this_hook_is_unpredictable ] -> t
end

module Single_focus_hook () : sig
  (* CONSIDER USING [Bonsai_web.Effect.Focus.*] functions *)

  (* A hook that makes the element it is attached to become focused immediately after the
     attribute is applied. Afterward, the attribute has no effect on the element or any
     other element.

     Since an element in the virtual dom can be removed and re-inserted into the DOM, a
     hook which focuses an element every time its [on_mount] function is called will not
     have the right behavior. Elements which move from one part of the tree to another may
     unexpectedly gain focus.

     To avoid this problem, we treat each instance of the attribute as distinct from all
     the other instances. Each individual focus attribute can only be used once before it
     is deactivated which prevents it from causing any elements from being focused again.

     This functor creates a new instance of a focus attribute. Since each functor
     instantiation is distinct, avoid calling this from within an Incremental graph, or
     you will not get the desired effect. *)

  val attr : [ `Read_the_docs__this_hook_is_unpredictable ] -> after:unit Ui_effect.t -> t
end

module No_op_hook (M : sig
    module Input : Hooks.Input

    val name : string
  end) : sig
  val attr : M.Input.t -> t
  val type_id : M.Input.t Type_equal.Id.t
end

module Expert : sig
  (** [contains_name] checks the attribute or group of attributes contains anything with
      the specified name.

      You probably shouldn't use this function. *)
  val contains_name : string -> t -> bool

  (* removes all the attributes that don't pass the predicate. *)
  val filter_by_kind
    :  t
    -> f:([> `Attribute | `Class | `Handler | `Hook | `Property | `Style ] -> bool)
    -> t

  (* [set_explicitly_print_locations] will explicitly turn on file location printing while
     in tests. This may print out brittle locations. *)
  val set_explicitly_print_locations : bool -> unit
end
