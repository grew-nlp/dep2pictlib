open Printf
open CamomileLibraryDefault
open CamomileLibrary

module Font_utilities = struct
  let oc = open_out "/tmp/tmp.svg" in
  close_out oc;
  ignore (Sys.command "chmod 777 /tmp/tmp.svg")

  let surface = Cairo.SVG.create ~fname:"/tmp/tmp.svg" ~width:1000. ~height:1000.
  let t = Cairo.create surface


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
    let asian_size = match get_text_dimension_aux ~bold ~italic fontname font_size "X" with (x,_,_) -> 1.5 *. x in

    let size_uchar uchar = 
      match get_text_dimension_aux ~bold ~italic fontname font_size
        (UTF8.init 1 (fun _ -> uchar))
      with 
      | (0.,_,_) -> asian_size
      | (x,_,_) -> x in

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
    (max w w_alt, h, d)



  let remove_tmp_file () =
    if Sys.file_exists "/tmp/tmp.svg"
    then Sys.remove "/tmp/tmp.svg"
end
