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

  val from_dep : dep:string -> t
  val load_dep : filename:string -> t

  val from_conll : conll:string -> t
  val load_conll : filename:string -> t

  val size_svg : t -> float * float
  val to_svg : t -> string
  val save_svg : filename:string -> t -> unit

  val save_pdf : filename:string -> t -> unit

  val save_png : filename:string -> t -> unit

  val conll_to_dep : conll:string -> string



(* old interface to be removed *)

    val graph_to_svg :
      Dep2pict_types.graph -> string * float * float * float option
    val fromXmlFileToSvgFile :
      ?debug:bool -> string -> string -> int -> float * float
    val fromDepFileToSvgFile : ?debug:bool -> 'a -> 'b -> 'c
    val fromXmlFileToSvgString : ?debug:bool -> string -> int -> string
    val fromDepFileToSvgString : string -> string
    val fromXmlStringToSvgFile :
      ?scale:int -> string -> string -> int -> float * float
    val fromDepStringToSvgFile : string -> string -> float * float
    val fromDepStringToSvgFile_with_pos :
      string -> string -> float * float * float option
    val fromXmlStringToSvgString : string -> 'a -> int -> string
    val fromDepStringToSvgString : string -> string
    val fromConllStringToSvgString : string -> string
    val fromConllStringToSvgFile : string -> string -> float * float
    val fromConllFileToSvgFile :
      ?debug:bool -> string -> string -> float * float
    val fromConllFileToDep : string -> string -> unit
    val fromConllStringToDepString : string -> string
    val fromConllStringToDep : string -> string -> unit
    val svg_to_png : string -> string -> unit
    val fromXmlFileToPng : string -> string -> int -> float * float
    val fromDepFileToPng : 'a -> string -> 'b * 'c
    val fromXmlStringToPng :
      ?scale:int -> string -> string -> int -> float * float
    val fromDepStringToPng : string -> string -> float * float
    val fromDepStringToPng_with_pos :
      string -> string -> float * float * float option
    val fromConllFileToPng : string -> string -> float * float
    val fromConllStringToPng : string -> string -> float * float
    val fromXmlFileToPdf : string -> string -> int -> float * float
    val fromDepFileToPdf : 'a -> string -> 'b * 'c
    val fromXmlStringToPdf :
      ?scale:int -> string -> string -> int -> float * float
    val fromDepStringToPdf : string -> string -> float * float
    val fromConllFileToPdf : string -> string -> float * float
    val fromConllStringToPdf : string -> string -> float * float



end
