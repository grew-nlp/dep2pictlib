open Printf
open CamomileLibraryDefault
open CamomileLibrary

open Dep2pict_utils


module Special_chars = struct
  let char_list = ref None

  let load filename =
    let res = ref [] in
    let in_ch = open_in filename in
    try
      while true do
        let line = input_line in_ch in
        let ch = UTF8.look line 0 in
        res := ch :: !res
      done  
    with End_of_file ->
    close_in in_ch;
    verb "[Special_chars.load] Loaded %d characters from file:%s\n%!" (List.length !res) filename;
    char_list := Some !res

  let check ch = match !char_list with
  | None -> false
  | Some l -> List.mem ch l
end

module Font_utilities = struct
  let oc = open_out "/tmp/tmp.svg" in
  close_out oc;
  ignore (Sys.command "chmod 777 /tmp/tmp.svg")

  let surface = Cairo.SVG.create ~fname:"/tmp/tmp.svg" ~width:1000. ~height:1000.
  let t = Cairo.create surface

  let get_width ?(bold=false) ?(italic=false) fontname size (text : string) =
    if text = ""
    then 0.
    else let ext = Cairo.text_extents t text in ext.Cairo.width

  let get_text_dimension_aux ?(bold=false) ?(italic=false) fontname size (text : string) =
    if text=""
    then
      begin
        Cairo.set_font_size t (float_of_int size);
        let ext2 = Cairo.font_extents t in
        (0.,ext2.Cairo.ascent,ext2.Cairo.descent)
      end
    else
      begin
        Cairo.select_font_face t fontname
          ~slant:(if italic then Cairo.Italic else Cairo.Upright)
          ~weight:(if bold then Cairo.Bold else Cairo.Normal);
        Cairo.set_font_size t (float_of_int size) ;
        let ext = Cairo.text_extents t text in
        let ext2 = Cairo.font_extents t in
        (ext.Cairo.width,ext2.Cairo.ascent,ext2.Cairo.descent)
      end

  (* "été" --> [| 2; 3; 5 |] *)
  let build_offset s =
    let ulen = UTF8.length s in
    let array = Array.make ulen 0 in
    let index = ref 0 in
    for i = 0 to ulen-1 do
      index := UTF8.next s !index;
      array.(i) <- !index
    done;
  array

  let alternate_dim ?(bold=false) ?(italic=false) fontname font_size text =
    let default_size = match get_text_dimension_aux ~bold ~italic fontname font_size "X" with (x,_,_) -> 1.5 *. x in
    verb "default_size=%f\n%!" default_size;

    let size_uchar uchar =
      if Special_chars.check uchar
      then default_size
      else get_width ~bold ~italic fontname font_size (UTF8.init 1 (fun _ -> uchar)) in

    (*  build the array of UTF8 position in the string *)
    let arr = build_offset text in

    let ch = UTF8.look text 0 in
    let size = ref (size_uchar ch) in

    Array.iter 
      (fun pos -> 
        if pos < String.length text
        then
          let ch = UTF8.look text pos in
          size := !size +. (size_uchar ch)
      ) arr;
    !size

  let get_text_dimension ?(bold=false) ?(italic=false) fontname font_size (text : string) =
    let (w,h,d) = get_text_dimension_aux ~bold ~italic fontname font_size text in
    let w_alt = alternate_dim ~bold ~italic fontname font_size text in
    verb "[Font_utilities.get_text_dimension] text=>>>%s<<<   w=%f   w_alt=%f\n%!" text w w_alt;
    (max w w_alt, h, d)

  let remove_tmp_file () =
    if Sys.file_exists "/tmp/tmp.svg"
    then Sys.remove "/tmp/tmp.svg"
end
