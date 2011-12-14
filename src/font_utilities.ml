module Font_utilities = struct

  let oc = open_out "/tmp/tmp.svg" in
  close_out oc;
  ignore (Sys.command "chmod 777 /tmp/tmp.svg")
	
  let surface = Cairo_svg.surface_create_for_channel (open_out "/tmp/tmp.svg") ~width_in_points:1000. ~height_in_points:1000.
  let t = Cairo.create surface
      
  let get_text_dimension ?(bold=false) ?(italic=false) fontname size text  = 
    
    if text=""
    then 
      ( 
        Cairo.set_font_size t (float_of_int size) ;
        let ext = Cairo.text_extents t " " in
        let ext2 = Cairo.font_extents t in
        let res = (0.,ext2.Cairo.ascent,ext2.Cairo.descent) in
        res
       ) 
    else 
      (
       Cairo.select_font_face t fontname
         (if italic then Cairo.FONT_SLANT_ITALIC else Cairo.FONT_SLANT_NORMAL)
         (if bold then Cairo.FONT_WEIGHT_BOLD else Cairo.FONT_WEIGHT_NORMAL);
       Cairo.set_font_size t (float_of_int size) ;
       let ext = Cairo.text_extents t text in
       let ext2 = Cairo.font_extents t in
       let res = (ext.Cairo.text_width,ext2.Cairo.ascent,ext2.Cairo.descent) in
(*			Printf.printf "----------<br/>word : %s<br/>font_height : %f<br/>ascent : %f<br/> descent : %f<br/>max_x_advance : %f<br/> max_y_advance : %f<br/>" text ext2.Cairo.font_height ext2.Cairo.ascent ext2.Cairo.descent ext2.Cairo.max_x_advance ext2.Cairo.max_y_advance;*)
(*			Printf.printf "font-height : %f<br/>" ext2.Cairo.font_height;*)
       res
      )
		
  let remove_tmp_file () = 
    if Sys.file_exists "/tmp/tmp.svg"
    then Sys.remove "/tmp/tmp.svg"
end
