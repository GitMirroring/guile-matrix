#!/bin/sh

[ -f MATRIX-VERSION ] || {
  echo "autogen.sh: run this command only at the top of a Matrix source tree."
  exit 1
}

if test -z "$AUTOMAKE" ; then
 for each in automake-1.9 automake-1.8 automake-1.7 automake-1.6 automake ; do
   AUTOMAKE=$each
   if test -n `which $each` ; then break ; fi
 done
fi

echo libtoolize --copy --automake --ltdl &&
libtoolize --copy --automake --ltdl &&
./matrix-aclocal.sh &&
echo autoheader &&
autoheader &&
echo autoconf &&
autoconf &&
echo $AUTOMAKE --add-missing &&
$AUTOMAKE --add-missing &&
echo Now run configure and make.
