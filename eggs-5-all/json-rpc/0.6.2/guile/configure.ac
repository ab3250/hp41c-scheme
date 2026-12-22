AC_INIT([guile-json-rpc], [0.6.1])
AC_CONFIG_SRCDIR([json-rpc.sld])
AC_CONFIG_AUX_DIR([build-aux])
AC_CONFIG_MACRO_DIR([m4])
AM_INIT_AUTOMAKE([-Wall -Werror foreign])

GUILE_PKG([3.0])
GUILE_PROGS
if test "x$GUILD" = "x"; then
   AC_MSG_ERROR(['guild' binary not found; please check your guile-3.x installation.])
fi

AC_CONFIG_FILES([Makefile])

AC_CONFIG_LINKS([json-rpc/private-impl.scm:../json-rpc/private-impl.scm
                 json-rpc/private.sld:json-rpc/private.sld
                 json-rpc/private/compat-guile-impl.scm:../json-rpc/private/compat-guile-impl.scm
                 json-rpc/private/compat.sld:json-rpc/private/compat.sld
                 json-rpc/lolevel-impl.scm:../json-rpc/lolevel-impl.scm
                 json-rpc/lolevel.sld:json-rpc/lolevel.sld
                 json-rpc.sld:json-rpc.sld
                 json-rpc-impl.scm:../json-rpc-impl.scm
                 README.md:../README.md])

GUILE_MODULE_REQUIRED([srfi srfi-145])
GUILE_MODULE_REQUIRED([srfi srfi-180])

AC_OUTPUT

echo
echo "*** $PACKAGE $VERSION has been successfully configured ***"
echo
echo "$PACKAGE is using:"
echo
echo "    --prefix=$prefix --libdir=$LIBDIR"
echo
echo "If you want to install in Guile system's directory re-run with:"
echo
echo "    --prefix=$GUILE_PREFIX --libdir=$GUILE_LIBDIR"
echo
