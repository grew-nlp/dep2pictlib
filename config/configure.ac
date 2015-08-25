#                                               -*- Autoconf -*-
# Process this file with autoconf to produce a configure script.

AC_PREREQ([2.63])
AC_INIT(libcaml-dep2pict, 2.15, bruno.guillaume@inria.fr)

AC_ARG_ENABLE(
	[config],
 	[AS_HELP_STRING([--enable-config], [Enable configuration check (default is yes)])],
	[config=$enableval],
	[config=yes])

if test "$config" = yes ; then

	# Checks for programs.
	AC_CHECK_PROGS(OCAMLC,ocamlc.opt ocamlc,no)
	if test "$OCAMLC" = no ; then
		AC_MSG_ERROR(Cannot find ocamlc)
	fi
        AC_SUBST(OCAMLC)

        AC_CHECK_PROGS(OCAMLOPT,ocamlopt.opt ocamlopt,no)
        if test "$OCAMLOPT" = no ; then
                AC_MSG_ERROR(Cannot find ocamlopt)
        fi
        AC_SUBST(OCAMLOPT)

	# Checks for libraries.
	AC_MSG_CHECKING(for ocaml library path)
	OCAMLLIB=$($OCAMLC -where)
	AC_MSG_RESULT($OCAMLLIB)
	if test "$OCAMLLIB" = ""; then
		AC_MSG_ERROR(Cannot find ocaml library path)
	fi
	AC_SUBST(OCAMLLIB)

	# Look for camllex and camlyacc
	AC_PATH_PROG(OCAMLLEX,ocamllex,no)
	if test "$OCAMLLEX" = no ; then
		AC_MSG_ERROR(Cannot find ocamllex)
	fi
	AC_SUBST(OCAMLLEX)

	AC_PATH_PROG(OCAMLYACC,ocamlyacc,no)
	if test "$OCAMLYACC" = no ; then
		AC_MSG_ERROR(Cannot find ocamlyacc)
	fi
	AC_SUBST(OCAMLYACC)

	AC_PATH_PROG(MENHIR,menhir,no)
	if test "$MENHIR" = "no"; then
		AC_MSG_ERROR(Cannot find menhir)
	fi
	AC_SUBST(MENHIR)

	AC_PATH_PROG(RSVG_CONVERT,rsvg-convert,no)
	if test "$RSVG_CONVERT" = no ; then
		AC_MSG_ERROR(Cannot find rsvg-convert)
	fi
	AC_SUBST(RSVG_CONVERT)

	# Look for ocamlfind
	AC_PATH_PROG(OCAMLFIND,ocamlfind,no)
	if test "$OCAMLFIND" = no ; then
		AC_MSG_WARN(Cannot find ocamlfind)
	fi
	AC_SUBST(OCAMLFIND)
	
    AC_PATH_PROG(OCAMLDEP,ocamldep.opt ocamldep,no)
    if test "$OCAMLDEP" = no ; then
        AC_MSG_ERROR(Cannot find ocamldep)
    fi
    AC_SUBST(OCAMLDEP)

	m4_include(ac_lib_checking.m4)

	AC_LIB_CHECKING(Xml-light,xml-light,xml-light,xml-light,XmlParser,"",true)
	AC_SUBST(XMLLIGHT_INCLUDE,$LIB_INCLUDE)
	
	AC_LIB_CHECKING(ANSITerminal,ANSITerminal,ANSITerminal,ANSITerminal,ANSITerminal,"",true)
	AC_SUBST(ANSITERMINAL_INCLUDE,$LIB_INCLUDE)
	
	AC_LIB_CHECKING(Cairo,cairo2,cairo2,cairo2,Cairo,"",true)
	AC_SUBST(CAIRO_INCLUDE,$LIB_INCLUDE)

    AC_LIB_CHECKING(Camomile,camomile,camomile,camomile,"CamomileLibraryDefault","bigarray.cma",true)
    AC_SUBST(CAMOMILE_INCLUDE,$LIB_INCLUDE)

	AC_LIB_CHECKING(Log,log,log,log,Log,"",true)
	AC_SUBST(LOG_INCLUDE,$LIB_INCLUDE)

	AC_ARG_ENABLE(
		[debug],
	 	[AS_HELP_STRING([--enable-debug], [Display debug trace])],
		[with_debug=$enableval],
		[with_debug=no])
	AC_ARG_ENABLE(
		[warning],
	 	[AS_HELP_STRING([--enable-warning], [Display warning trace])],
		[with_warning=$enableval],
		[with_warning=no])
	AC_ARG_ENABLE(
		[message],
	 	[AS_HELP_STRING([--enable-message], [Display message trace])],
		[with_message=$enableval],
		[with_message=yes])
	AC_ARG_ENABLE(
		[info],
	 	[AS_HELP_STRING([--enable-info], [Display info trace])],
		[with_info=$enableval],
		[with_info=yes])



	if test "x$with_debug" != xno ; then
		AC_SUBST(DEBUG,yes)
	else
		AC_SUBST(DEBUG,no)
	fi
	if test "x$with_warning" != xno ; then
		AC_SUBST(WARNING,yes)
	else
		AC_SUBST(WARNING,no)
	fi
	if test "x$with_message" != xno ; then
		AC_SUBST(MESSAGE,yes)
	else
		AC_SUBST(MESSAGE,no)
	fi
	if test "x$with_info" != xno ; then
		AC_SUBST(INFO,yes)
	else
		AC_SUBST(INFO,no)
	fi
fi

AC_SUBST(SET_MAKE)
AC_CONFIG_FILES(Makefile src/Makefile test/Makefile config/Makefile)
AC_PROG_MAKE_SET
AC_OUTPUT

echo ""
echo "Some information"
echo ""
cd config && make infos
echo ""
