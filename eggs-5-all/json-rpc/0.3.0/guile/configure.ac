AC_INIT([guile-json-rpc], [0.2.10])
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
                 srfi/srfi-145.sld:../srfi/srfi-145.sld
                 srfi/180/body.scm:../srfi/180/body.scm
                 README.md:../README.md])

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
