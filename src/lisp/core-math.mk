# -*- Mode: makefile -*-

# Sources for the core-math special functions.  Selected by setting
# MATH_LIB = core-math in the Config file.

CPPFLAGS += -DFEATURE_CORE_MATH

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
