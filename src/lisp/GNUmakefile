# $Header: /Volumes/share2/src/cmucl/cvs2git/cvsroot/src/lisp/GNUmakefile,v 1.39 2010/10/14 17:47:12 rtoy Exp $

# These tell gmake where to look for .h, .c and .S files.  Mostly for
# building the binary outside of the src tree.

PATH1 = ../../src/lisp
vpath %.h $(PATH1)
vpath %.c $(PATH1)
vpath %.S $(PATH1)

CMULOCALE = ../../src/i18n/locale
vpath %.pot $(CMULOCALE)
vpath %.po  $(CMULOCALE)
vpath %.mo  $(CMULOCALE)

all: lisp.nm


# errno-defs.lisp doesn't need internals.inc, which may not exist yet.
ifneq ($(MAKECMDGOALS),errno-defs.lisp)
-include internals.inc
endif
include Config

# Solaris generally has msgfmt, but our sparc machine doesn't;
# However, it does have gmsgfmt so allow Config to set the correct
# program.  Default to msgfmt if otherwise not set.
MSGFMT ?= msgfmt

# Commands used to dump the macros defined in errno.h and to
# preprocess its input.  The defaults work for gcc and clang.
#CPP_DUMP_MACROS ?= $(CC) -E -dM -

# Need rem_pio2 routines because double-double routines need these for
# pi reduction.  This is independent of whether we are using core-math
# or not.
OPENLIBM_DIR = openlibm
CPPFLAGS += -I $(PATH1)/$(OPENLIBM_DIR) -DOPENLIBM_USE_HOST_MATH_H

# Need k_rem_pio2.c because double-double routines need this for
# pi reduction.  This is independent of whether we are using core-math
# or not.
REM_PIO2 = $(OPENLIBM_DIR)/k_rem_pio2.c

SCALBN = $(OPENLIBM_DIR)/s_scalbn.c \
	 $(OPENLIBM_DIR)/s_scalbnf.c

# openlibm sources
OPENLIBM_DOUBLE = \
	$(OPENLIBM_DIR)/e_acos.c \
	$(OPENLIBM_DIR)/e_acosh.c \
	$(OPENLIBM_DIR)/e_asin.c \
	$(OPENLIBM_DIR)/e_atan2.c \
	$(OPENLIBM_DIR)/e_atanh.c \
	$(OPENLIBM_DIR)/e_cosh.c \
	$(OPENLIBM_DIR)/e_exp.c \
	$(OPENLIBM_DIR)/e_hypot.c \
	$(OPENLIBM_DIR)/e_log10.c \
	$(OPENLIBM_DIR)/e_log.c \
	$(OPENLIBM_DIR)/e_log2.c \
	$(OPENLIBM_DIR)/e_pow.c \
	$(OPENLIBM_DIR)/e_rem_pio2.c \
	$(OPENLIBM_DIR)/e_sinh.c \
	$(OPENLIBM_DIR)/k_cos.c \
	$(OPENLIBM_DIR)/k_sin.c \
	$(OPENLIBM_DIR)/k_tan.c \
	$(OPENLIBM_DIR)/k_exp.c \
	$(OPENLIBM_DIR)/s_asinh.c \
	$(OPENLIBM_DIR)/s_atan.c \
	$(OPENLIBM_DIR)/s_cos.c \
	$(OPENLIBM_DIR)/s_expm1.c \
	$(OPENLIBM_DIR)/s_log1p.c \
	$(OPENLIBM_DIR)/s_sin.c \
	$(OPENLIBM_DIR)/s_sincos.c \
	$(OPENLIBM_DIR)/s_tan.c \
	$(OPENLIBM_DIR)/s_tanh.c

OPENLIBM_FLOAT = \
	$(patsubst %.c, %f.c, $(OPENLIBM_DOUBLE))

OPENLIBM_SRCS = $(OPENLIBM_DOUBLE) $(OPENLIBM_FLOAT)

# core-math routines
CORE_MATH_64=core-math/src/binary64

CORE64_SRCS=\
	$(CORE_MATH_64)/sin/sin.c \
	$(CORE_MATH_64)/cos/cos.c \
	$(CORE_MATH_64)/tan/tan.c \
	$(CORE_MATH_64)/atan2/atan2.c \
	$(CORE_MATH_64)/asin/asin.c \
	$(CORE_MATH_64)/acos/acos.c \
	$(CORE_MATH_64)/atan/atan.c \
	$(CORE_MATH_64)/sinh/sinh.c \
	$(CORE_MATH_64)/cosh/cosh.c \
	$(CORE_MATH_64)/tanh/tanh.c \
	$(CORE_MATH_64)/asinh/asinh.c \
	$(CORE_MATH_64)/acosh/acosh.c \
	$(CORE_MATH_64)/atanh/atanh.c \
	$(CORE_MATH_64)/exp/exp.c \
	$(CORE_MATH_64)/log/log.c \
	$(CORE_MATH_64)/log10/log10.c \
	$(CORE_MATH_64)/log2/log2.c \
	$(CORE_MATH_64)/pow/pow.c \
	$(CORE_MATH_64)/hypot/hypot.c \
	$(CORE_MATH_64)/log1p/log1p.c \
	$(CORE_MATH_64)/expm1/expm1.c \
	$(CORE_MATH_64)/sincos/sincos.c

CORE_MATH_32=core-math/src/binary32
CORE32_SRCS=\
	$(CORE_MATH_32)/sin/sinf.c \
	$(CORE_MATH_32)/cos/cosf.c \
	$(CORE_MATH_32)/tan/tanf.c \
	$(CORE_MATH_32)/atan2/atan2f.c \
	$(CORE_MATH_32)/asin/asinf.c \
	$(CORE_MATH_32)/acos/acosf.c \
	$(CORE_MATH_32)/atan/atanf.c \
	$(CORE_MATH_32)/sinh/sinhf.c \
	$(CORE_MATH_32)/cosh/coshf.c \
	$(CORE_MATH_32)/tanh/tanhf.c \
	$(CORE_MATH_32)/asinh/asinhf.c \
	$(CORE_MATH_32)/acosh/acoshf.c \
	$(CORE_MATH_32)/atanh/atanhf.c \
	$(CORE_MATH_32)/exp/expf.c \
	$(CORE_MATH_32)/log/logf.c \
	$(CORE_MATH_32)/log10/log10f.c \
	$(CORE_MATH_32)/log2/log2f.c \
	$(CORE_MATH_32)/pow/powf.c \
	$(CORE_MATH_32)/hypot/hypotf.c \
	$(CORE_MATH_32)/log1p/log1pf.c \
	$(CORE_MATH_32)/expm1/expm1f.c \
	$(CORE_MATH_32)/sincos/sincosf.c

CORE_MATH_SRCS = $(CORE64_SRCS) $(CORE32_SRCS)


# Config selects the library for the special functions by setting
# MATH_LIB to core-math or openlibm.  Default to openlibm if it's not
# set.
MATH_LIB ?= openlibm

ifeq ($(MATH_LIB),core-math)
  # Tells irrat.c to use core-math function names.
  CPPFLAGS += -DFEATURE_CORE_MATH
  MATH_SRCS = $(CORE_MATH_SRCS)
else ifeq ($(MATH_LIB),openlibm)
  MATH_SRCS = $(OPENLIBM_SRCS)
else
  $(error MATH_LIB must be core-math or openlibm, not "$(MATH_LIB)")
endif

FDLIBM = setexception.c


SRCS = lisp.c coreparse.c alloc.c monitor.c print.c interr.c \
	vars.c parse.c interrupt.c search.c validate.c globals.c \
	dynbind.c breakpoint.c regnames.c backtrace.c save.c purify.c \
	runprog.c time.c case-mapping.c exec-init.c \
	irrat.c \
	$(REM_PIO2) \
	$(SCALBN) \
	$(MATH_SRCS) \
	${FDLIBM} ${ARCH_SRC} ${ASSEM_SRC} ${OS_SRC} ${GC_SRC}


OBJS = $(patsubst %.c,%.o,$(patsubst %.S,%.o,$(patsubst %.s,%.o,$(SRCS))))

### Don't look in RCS for the files, because we might not want the latest.
%: RCS/%,v

lisp.nm: lisp lisp.a
	echo 'Map file for lisp version ' `cat version` > ,lisp.nm
	$(NM) lisp | grep -v " [F] " >> ,lisp.nm
	mv ,lisp.nm lisp.nm

version.o : version.c version
	expr 1 + `cat version` > ,version
	mv ,version version
	$(CC) ${CFLAGS} $(CPPFLAGS) -DVERSION=`cat version` -c $<

lisp: ${OBJS} version.o
	$(CC) -g ${OS_LINK_FLAGS} -o ,lisp $^ ${OS_LIBS} -lm
	mv -f ,lisp lisp

# Create a library out of all the object files so we can build an
# executable.  However, we need to remove exec-init.o from the library
lisp.a:	version.o ${OBJS} ${EXEC_FINAL_OBJ}
	$(AR) crs lisp.a ${OBJS} version.o
ifneq (${EXEC_FINAL_OBJ},)
	$(AR) d lisp.a exec-init.o
endif

version:
	echo 0 > version

internals.h internals.inc:
	@echo "You must run genesis to create internals.h!"
	@false

# Create DEFCONSTANT forms for the errno values defined in errno.h.
# The results are sorted in ascending numerical order and aliases
# follow the original definition.  Used by bin/create-errno.sh.

# Create C program that prints out the defconstant expressions we
# want.  The awk program takes the output of the preprocessor and
# finds all the entries that look like "#define E..." and extracts the
# name.  This gets converted to a printf that prints "(defconstant "
# followed by the name and the actual value and a closing paren.
#
# It's an error if some Config doesn't define CPP_DUMP_MACROS.
errno-defs.c :
	$(if $(CPP_DUMP_MACROS),,$(error CPP_DUMP_MACROS must be defined in Config))
	@{ echo '#include <stdio.h>'; \
	  echo '#include <errno.h>'; \
	  echo 'int main(void) {'; \
	  echo '#include <errno.h>' | $(CPP_DUMP_MACROS) | \
	    awk '/^#define[ \t]+E[A-Z0-9]+[ \t]/ { printf "  printf(\"(defconstant %%s %%d)\\n\", \"%s\", %s);\n", $$2, $$2 }'; \
	  echo '  return 0;'; \
	  echo '}'; } > $@

errno-defs : errno-defs.c
	$(CC) $(CPPFLAGS) $(CFLAGS) -o errno-defs errno-defs.c

# Use the generated errno-defs program to get all the errno values
# which look like "(defconstant EAGAIN n)".
#
# We sort these numerically (-k3,3n) by the third field (value) and
# break ties by the second field (-k2,2).  Then aliases with the same
# value always come in the same order.
errno-defs.lisp: errno-defs
	./errno-defs | LC_ALL=C sort -k3,3n -k2,2 > $@
	$(RM) errno-defs errno-defs.c

.PHONY : errno-defs.c errno-defs errno-defs.lisp

clean:
	$(RM) Depends $(OBJS) lisp lisp.nm core lisp.a errno-defs errno-defs.c errno-defs.lisp
	echo 'Map file for lisp version 0' > lisp.nm

depend: Depends

Depends: ${SRCS}
	$(CC) ${DEPEND_FLAGS} ${CFLAGS} ${CPPFLAGS} $^ > ,depends
	mv ,depends Depends

# Don't make Depends just for errno-defs.lisp.
ifneq ($(MAKECMDGOALS),errno-defs.lisp)
-include Depends
endif

# Find all directories in ../i18n/locale.  These are the locales we
# currently support.

# This would be a nice way to do it so we don't have to keep track of
# the directories, but Solaris' find doesn't grok -depth 1
#LOCALES=$(patsubst ../i18n/locale/%, %, $(shell find ../i18n/locale -type d -depth 1))
LOCALES=en@piglatin ko

# Convert locale names to the appropriate path where we want the mo files to go.
LOCALE_DIRS = $(patsubst %, i18n/locale/%/LC_MESSAGES, $(LOCALES))

# When processing the translations, we merge the po file from the src
# directory with the appropriate pot file.  The result is placed in
# the build directory.  Then we compare the original po file with the
# newly generated one (but sorting both before comparing).  If they
# are different we print out a note so that we know to look into it
# and decide if the po file in the src directory needs to be updated.
#
# The sorting is done so that differences in order of the lines is not
# important.  In particular, msgmerge on OSX wants to put the
# Language: line after the Content-Transfer-Encoding line.  But on
# FreeBSD, it moves the line to after the Language-Team line.  This
# makes things messy.  Hence, sort and diff.
translations: 
	for pot in ../../src/i18n/locale/*.pot; do \
	  for po in $(LOCALE_DIRS); do \
            d=`dirname $$pot`; \
	    f=`basename $$pot .pot`; \
	    echo ; \
	    echo '***' Processing $$f.pot:  $$po; \
	    msgmerge -v ../../src/$$po/$$f.po $$pot -o ../$$po/$$f.po; \
	    $(MSGFMT) -v  ../$$po/$$f.po -o ../$$po/$$f.mo; \
	    sort < ../$$po/$$f.po > /tmp/$$$$-updated-$$f.po; \
	    sort < ../../src/$$po/$$f.po > /tmp/$$$$-orig-$$f.po; \
	    diff -uw /tmp/$$$$-orig-$$f.po /tmp/$$$$-updated-$$f.po || echo "Warning:  $$po/$$f.po changed"; \
	    rm -f /tmp/$$$$-updated-$$f.po /tmp/$$$$-orig-$$f.po; \
	  done; done

.PHONY : translations

# Like translations, but we don't compute the diff.  We just overwrite
# the po files in the repository so that we can tell if the
# translations have changed and need to be updated.  (This is what the
# old translations used to do.)
translations-update: 
	for pot in ../../src/i18n/locale/*.pot; do \
	  for po in $(LOCALE_DIRS); do \
            d=`dirname $$pot`; \
	    f=`basename $$pot .pot`; \
	    touch ../../src/$$po/$$f.po; \
	    echo ; \
	    echo '***' Processing $$f.pot:  $$po; \
	    msgmerge -v ../../src/$$po/$$f.po $$pot -o ../../src/$$po/$$f.po; \
	    $(MSGFMT) -v  ../../src/$$po/$$f.po -o ../$$po/$$f.mo; \
	  done; done


