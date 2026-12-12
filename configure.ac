dnl -*- Autoconf -*-

dnl Laco uses plain Autoconf and GNU make.  No Automake, Hall, or Guix.
AC_PREREQ([2.69])
AC_INIT([laco],
m4_esyscmd([sed -n 's/^LACO_EFFECTIVE_VERSION=//p' .LACO-VERSION | head -1 | tr -d '\n']),
[https://github.com/hardenedlinux/laco/issues])
AC_CONFIG_SRCDIR([laco])
AC_CONFIG_AUX_DIR([build-aux])

AC_PREFIX_DEFAULT([/usr/local])
AC_PROG_INSTALL


AC_ARG_VAR([GUILE], [Guile interpreter])
AC_ARG_VAR([GUILD], [Guile compiler])

AC_PATH_PROG([GUILE], [guile])
AC_PATH_PROG([GUILD], [guild])

AS_IF([test -z "$GUILE"],
      [AC_MSG_ERROR([Guile interpreter not found])])
AS_IF([test -z "$GUILD"],
      [AC_MSG_ERROR([guild compiler not found])])

AC_MSG_CHECKING([whether Guile is usable])
AS_IF(["$GUILE" -c '(exit 0)' >/dev/null 2>&1],
      [AC_MSG_RESULT([yes])],
      [AC_MSG_RESULT([no])
       AC_MSG_ERROR([Guile cannot be executed])])

dnl Install alongside Guile by default (e.g. /usr on Debian/Ubuntu),
dnl unless the caller passed --prefix explicitly.
AC_MSG_CHECKING([Guile installation prefix])
guile_prefix=$(dirname "$(dirname "$GUILE")")
AS_CASE([" $ac_configure_args "],
        [*--prefix=*], [],
        [AS_IF([test -n "$guile_prefix"], [prefix="$guile_prefix"])])
AC_MSG_RESULT([$prefix])

AC_MSG_CHECKING([Guile site module directory])
AC_ARG_WITH([guile-site-dir],
  [AS_HELP_STRING([--with-guile-site-dir=DIR],
                  [Guile Scheme module installation directory])],
  [guilemoduledir="$withval"],
  [guilemoduledir=`"$GUILE" -c '(display (%site-dir))' 2>/dev/null`])
AS_IF([test -z "$guilemoduledir"],
      [AC_MSG_ERROR([cannot determine Guile site module directory])])
AC_MSG_RESULT([$guilemoduledir])

AC_MSG_CHECKING([Guile compiled cache directory])
AC_ARG_WITH([guile-site-ccache-dir],
  [AS_HELP_STRING([--with-guile-site-ccache-dir=DIR],
                  [Guile compiled object installation directory])],
  [guileobjectdir="$withval"],
  [guileobjectdir=`"$GUILE" -c '(display (%site-ccache-dir))' 2>/dev/null`])
AS_IF([test -z "$guileobjectdir"],
      [AC_MSG_ERROR([cannot determine Guile compiled cache directory])])
AC_MSG_RESULT([$guileobjectdir])

. "$srcdir/.LACO-VERSION"
VERSION="$PACKAGE_VERSION"

AC_SUBST([GUILE])
AC_SUBST([GUILD])
AC_SUBST([LACO_VERSION])
AC_SUBST([LACO_MAJOR_VERSION])
AC_SUBST([LACO_MINOR_VERSION])
AC_SUBST([LACO_MICRO_VERSION])
AC_SUBST([LACO_EFFECTIVE_VERSION])
AC_SUBST([guilemoduledir])
AC_SUBST([guileobjectdir])

AC_CONFIG_FILES([
  Makefile
  pre-inst-env
  scripts/laco
], [chmod +x pre-inst-env scripts/laco])

AC_OUTPUT
