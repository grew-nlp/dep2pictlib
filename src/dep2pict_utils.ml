(**
 Quelques fonctions plus utiles les unes que les autres
 *)

open Dep2pict_types

let transform_float strf = 
(*	Printf.printf "%f :: %f\n" strf (float_of_int (int_of_float strf));*)
	if ((strf -. (float_of_int (int_of_float strf))) = 0.) then
		let s = (Printf.sprintf "%.0f" strf) in
		s
	else
		Str.global_replace (Str.regexp ",") "." (Printf.sprintf "%.5f" strf)


(**
 Lecture d'un fichier texte
 @param patch le chemin d'acces au fichier a lire
 @return une chaine de caracteres représentant le contenu du fichier lu
 *)
let readFile path =
    (*Receveur qui contiendra le texte du fichier*)
    let text =
    (*Le descripteur pointant sur le fichier*)
    let file = open_in path in
    (*Récupère la taille du fichie pour fixer plus tard la taille du buffer*)
    let fileSize = in_channel_length file in
    (*Initialisation du buffer à la taille du fichier*)
    let buffer = String.create fileSize in
    really_input file buffer 0 fileSize;
    (*Le buffer a récupérer le texte du fichier, on peut fermer le descripteur*)
    close_in file;
    (*On transfert le contenu du buffer dans le receveur*)
    buffer in text;;
    
(**
 Détermine le maximum entre deuxs valeurs
 @param a la premiere valeur
 @param b la deuxieme valeur
 @return le maximum entre a et b
 *)
let max a b = if (a>b) then a else b;;
   let min a b = if (a>b) then b else a;;
   
let abs_f f = if (f>0.) then f else -1.*.f

(**
 Reecriture de string_of_int
 *)
let soi i = string_of_int i;;

(**
 Reecriture de string_of_float
 *)
let sof f = string_of_float f;;


(**
 Reecriture de float_of_string
 *)
let fos s = float_of_string s;;


(**
 Reecriture de int_of_string
 *)
let ios s = int_of_string s;;

(**
 Reecriture de float_of_int
 *)
let foi i = float_of_int i;;

(**
 Reecriture de int_of_float
 *)
let iof i = int_of_float i;;

(**
 Reecriture de bool_of_string
 *)
let bos s = bool_of_string s;;
		
exception Cant_parse of ((int*string) list)
exception Cant_find_index of string
exception Id_already_in_use of string
exception Loop_in_dependencies of string
		
		
		
		
