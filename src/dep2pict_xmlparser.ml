open Xml
open Dtd
open XmlParser
open Dep2pict_types
open Dep2pict_utils

module Dep2pict_Xml_Parser = struct

  exception Xml_error of string

  let parse text n = 	
    let graph = ref { 
      nodes=Nodes.empty; 
      edges=Edges.empty;  
      gr_graph=true;
      scale=200;
      background="white"; 
      opacity=1.; 
      vspace=10.; 
      hspace=5.; 
      word_spacing=20.; 
      subword_size=5;
      subgroup_size=7;
      supgroup_size=7;
      edge_label_size=7;
      margin_bottom=10.; 
      margin_left=10.; 
      margin_right=10.; 
      margin_top=10.; 
      word_size=12;
      fontname="Monospace";
    } in

    let current_node = ref (Xml.PCData "") in
    let current_attribute = ref "" in
    let current_node_to_string () = 
      match !current_node with
	| Element (tag,atts,_) ->
	  let res = ref ("<"^tag^" ") in
	  List.iter 
            (fun (n,v) -> res := !res^n^"=\""^v^"\" ") atts;
	  !res^">"
	| PCData d -> d in

    try
      let get_str_attribute xml att =
	current_attribute := att;
	Xml.attrib xml att in
      (* let get_int_attribute xml att = *)
      (*   current_attribute := att; *)
      (*   int_of_string (Xml.attrib xml att) in *)
      let try_get_str_attribute xml att default =
	current_attribute := att;
	try Xml.attrib xml att with _ -> default in
      let try_get_int_attribute xml att default =
	current_attribute := att;
	int_of_string (try Xml.attrib xml att with _ -> string_of_int default) in
      let try_get_bool_attribute xml att default =
	current_attribute := att;
	bool_of_string (try Xml.attrib xml att with _ -> string_of_bool default) in
			
      let xmlparser = XmlParser.make () in
      XmlParser.prove xmlparser true;
      let xml = XmlParser.parse xmlparser (SString text) in
      let dtd = Dtd.check (Dtd.parse_file (DATADIR^"dtd.xml")) in
      let xml = Dtd.prove dtd "SENTENCE" xml in
						
      (* <D> *)
      let deps = Xml.children xml in
      let wanted_dep = List.nth deps (n-1) in
      current_node := wanted_dep;
      (* required attributes *)
      let dep_type = get_str_attribute wanted_dep "type" in
      !graph.gr_graph <- dep_type = "gr_graph";
      (* implied attributes *)
      !graph.scale <- try_get_int_attribute wanted_dep "scale" 200;
      !graph.background <- try_get_str_attribute wanted_dep "background" "white";
      !graph.opacity <- float_of_int (try_get_int_attribute wanted_dep "opacity" 100) /. 100.;
      !graph.vspace <- float_of_int (try_get_int_attribute wanted_dep "vspace" 10);
      !graph.hspace <- float_of_int (try_get_int_attribute wanted_dep "hspace" 5);
      !graph.fontname <- try_get_str_attribute wanted_dep "fontname" "Arial";
      !graph.word_spacing <- float_of_int (try_get_int_attribute wanted_dep "word_spacing" 20);
      !graph.word_size <- try_get_int_attribute wanted_dep "word_size" 12;
      !graph.edge_label_size <- try_get_int_attribute wanted_dep "edge_label_size" 7;
      !graph.subword_size <- try_get_int_attribute wanted_dep "subword_size" 7;
      !graph.subgroup_size <- try_get_int_attribute wanted_dep "subgroup_size" 7;
      !graph.supgroup_size <- try_get_int_attribute wanted_dep "supgroup_size" 7;
      !graph.margin_top <- float_of_int (try_get_int_attribute wanted_dep "margin_top" 10);
      !graph.margin_bottom <- float_of_int (try_get_int_attribute wanted_dep "margin_bottom" 10);
      !graph.margin_right <- float_of_int (try_get_int_attribute wanted_dep "margin_right" 10);
      !graph.margin_left <- float_of_int (try_get_int_attribute wanted_dep "margin_left" 10);
      List.iter 
        (fun child ->
 	  match (Xml.tag child) with
 	    | "T" ->
 	      let word = {
                input_id = "unset_from_xml";
		windex= !Dep2pict_global.index;
		wx=0.;
		wy=0.;
		wwidth=0.;
		wheight=0.;
		text= Xml.pcdata (List.hd (Xml.children child));
		italic=try_get_bool_attribute child "italic" false;
		bold=try_get_bool_attribute child "bold" false;
		subword=try_get_str_attribute child "label" "";
		original_subword=try_get_str_attribute child "label" "";
		forecolor=try_get_str_attribute child "forecolor" "black";
		subcolor= try_get_str_attribute child "subcolor" "black";
		wnb_edges_left_top=0;
		wnb_edges_right_top=0;
		wnb_edges_left_bottom=0;
		wnb_edges_right_bottom=0;
		windex_x= 0;
	      } in
	      let id = get_str_attribute child "id" in
	      begin 
		try 
		  ignore(StringMap.find id !Dep2pict_global.i);
		  raise (Id_already_in_use id)
		with Not_found -> Dep2pict_global.i := StringMap.add id (word.windex,W) !Dep2pict_global.i
	      end;
	      incr Dep2pict_global.index;
	      !graph.nodes <- Nodes.add (Word word) !graph.nodes;
 	      ()
 	    | "G" -> 
	      if !graph.gr_graph
              then
                begin
		  let id = get_str_attribute child "id" in
		  let f = get_str_attribute child "start"
                  and t = get_str_attribute child "end" in
		  let fi = try fst (StringMap.find f !Dep2pict_global.i) with Not_found -> raise (Cant_find_index f) in
		  let ti = try fst (StringMap.find t !Dep2pict_global.i) with Not_found -> raise (Cant_find_index t) in
		  let res = 
		    begin
		      if fi > ti
                      then raise (Cant_find_index (Printf.sprintf "%s to %s" f t))
                      else 
                        if ti = fi 
                        then [fi]
                        else (
                          let nodes = ref [] in
			  for i = fi to ti do
			    nodes := i::(!nodes)
			  done;
			  List.rev !nodes
		        );
		    end in
	 	  let group = {
		    gindex= !Dep2pict_global.index;
		    gid=id;
		    gx=0.;
		    gy=0.;
		    gwidth=0.;
		    gheight=0.;
		    gnodes=res;
		    gbordercolor=try_get_str_attribute child "bordercolor" "black";
		    gnb_edges_left=0;
		    gnb_edges_right=0;
		    gindex_x=0;
		    gbackground=try_get_str_attribute child "background" "white";
		    gsubword=try_get_str_attribute child "label" "";
		    gsupword=try_get_str_attribute child "title" "";
		  } in
		  begin 
		    try 
		      ignore(StringMap.find id !Dep2pict_global.i);
		      raise (Id_already_in_use id)
		    with Not_found -> Dep2pict_global.i := StringMap.add id (group.gindex,G) !Dep2pict_global.i
		  end;
		  incr Dep2pict_global.index;
		  !graph.nodes <- Nodes.add (Group group) !graph.nodes;
	        end
 	    | "R" ->
 	      let first_node = begin 
		try StringMap.find (get_str_attribute child "from") !Dep2pict_global.i;
		with Not_found -> raise (Cant_find_index (get_str_attribute child "from"))
	      end in
	      let second_node = begin 
		try StringMap.find (get_str_attribute child "to") !Dep2pict_global.i;
		with Not_found -> raise (Cant_find_index (get_str_attribute child "to"))
	      end in
	      let is_for_words = (snd first_node) = W && (snd second_node) = W in
	      if is_for_words
              then (
	 	let edge = {
                  edge_id = "TODO_R";
		  wefrom_node = fst first_node;
		  weto_node = fst second_node;
		  wecolor = try_get_str_attribute child "color" "black";
		  weforecolor = try_get_str_attribute child "forecolor" "black";
		  webgcolor = try_get_str_attribute child "bgcolor" "transparent";
		  westyle = try_get_str_attribute child "style" "solid";
		  weindex = Edges.cardinal !graph.edges;
		  welevel = 0.;
		  welabel_offset_pos=0.;
		  welabel_offset_neg=0.;
		  welabel_align=0;
		  welabel = try_get_str_attribute child "label" "";
		  wetop = not (try_get_bool_attribute child "bottom" false);
		  weoriented = not (try_get_bool_attribute child "unoriented" false);
		  wex1 = 0.;
		  wex2 = 0.;
		  wex3 = 0.;
		  wex4 = 0.;
		  wey1 = 0.;
		  wey2 = 0.;
		  wey3 = 0.;
		  wey4 = 0.;
		} in
		if (edge.wefrom_node = edge.weto_node) 
                then (raise (Dep2pict_utils.Loop_in_dependencies (Printf.sprintf "from '%d' to '%d'" edge.wefrom_node edge.weto_node)));
		!graph.edges <- Edges.add (Word_edge edge) !graph.edges;
						)
              else 
                if !graph.gr_graph
                then (
		  let edge = {
                    gedge_id = "Unset";
		    gefrom_node = fst first_node;
		    geto_node = fst second_node;
		    gecolor = try_get_str_attribute child "color" "black";
		    geforecolor = try_get_str_attribute child "forecolor" "black";
		    gebgcolor = try_get_str_attribute child "bgcolor" "transparent";
		    gestyle = try_get_str_attribute child "style" "solid";
		    geindex = Edges.cardinal !graph.edges;
		    gelevel = 0.;
		    gelabel_offset_pos=0.;
		    gelabel_offset_neg=0.;
		    gelabel_align=0;
		    gelabel = try_get_str_attribute child "label" "";
		    georiented = not (try_get_bool_attribute child "unoriented" false);
		    gex1 = 0.;
		    gex2 = 0.;
		    gex3 = 0.;
		    gex4 = 0.;
		    gey1 = 0.;
		    gey2 = 0.;
		    gey3 = 0.;
		    gey4 = 0.;
		    gefrom_word=false;
		  } in
		  if (edge.gefrom_node = edge.geto_node) 
                  then (raise (Dep2pict_utils.Loop_in_dependencies (Printf.sprintf "from '%d' to '%d'" edge.gefrom_node edge.geto_node)));
		  !graph.edges <- Edges.add (Group_edge edge) !graph.edges;
		)
 	    | _ -> ()
 	) (Xml.children wanted_dep);
 			
      (* </D> *)
      !graph
    with 
      | Xml.Error (error_msg,error_pos) -> 
	raise (Xml_error ("Can't parse the xml string : "^(Xml.error (error_msg,error_pos))))
      | Xml.No_attribute msg -> raise (Xml_error ("Can't find required attribute '"^msg^"' in node '"^(current_node_to_string ())^"'"))
      | Dtd.Parse_error error_msg -> raise (Xml_error ("Error in parsing the dtd : "^(Dtd.parse_error error_msg)))
      | Dtd.Check_error error_msg -> raise (Xml_error ("Error in checking the dtd : "^(Dtd.check_error error_msg)))
      | Dtd.Prove_error error_msg -> raise (Xml_error ("Can't prove the xml string with the dtd : "^(Dtd.prove_error error_msg)))
      | Failure msg -> 
	begin
	  match msg with
	    | "nth" -> raise (Xml_error ("Can't access to the requested dependencies structure! ("^(string_of_int n)^")"))
	    | "int_of_string" -> raise (Xml_error ("Invalid integer value for attribute '"^(!current_attribute)^"' in node '"^(current_node_to_string ())^"'"))
	    | "float_of_string" -> raise (Xml_error ("Invalid float value for attribute '"^(!current_attribute)^"' in node '"^(current_node_to_string ())^"'"))
	    | _ -> raise (Failure (msg))
	end
end
