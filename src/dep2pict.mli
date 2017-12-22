open Conll

module Dep2pict : sig
  val set_verbose : unit -> unit
  val load_special_chars : string -> unit

  exception Parse_error of (int * string) list
  exception Loop_in_dep of string
  exception Unknown_index of string
  exception Id_already_in_use_ of string
  exception Conll_format of string
  exception Rsvg_convert_unavailable

  type t = Dep2pict_types.graph

  val from_dep : ?rtl:bool -> dep:string -> t
  val load_dep : ?rtl:bool -> filename:string -> t

  val from_conll : ?rtl:bool -> conll:Conll.t -> t
  val load_conll : ?rtl:bool -> filename:string -> t



  val to_svg : t -> string
  val save_svg : filename:string -> t -> unit

  val save_pdf : filename:string -> t -> unit

  val save_png : filename:string -> t -> unit

  val conll_to_dep : conll:Conll.t -> string

  (** [highlight_shift ()] returns the leftmost position highlighted in the last dep struct built. *)
  val highlight_shift: unit -> float option
end
