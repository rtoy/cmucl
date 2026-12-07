# -*- Mode: makefile -*-

# Sources for the openlibm special functions.

# Need rem_pio2 routines because double-double routines need these for
# pi reduction.  This is independent of whether we are using core-math
# or not.
OPENLIBM_DIR = openlibm
CPPFLAGS += -I $(PATH1)/$(OPENLIBM_DIR) -DOPENLIBM_USE_HOST_MATH_H

REM_PIO2 = \
	$(OPENLIBM_DIR)/e_rem_pio2.c \
	$(OPENLIBM_DIR)/k_rem_pio2.c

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
	$(OPENLIBM_DIR)/s_scalbn.c \
	$(OPENLIBM_DIR)/s_sin.c \
	$(OPENLIBM_DIR)/s_sincos.c \
	$(OPENLIBM_DIR)/s_tan.c \
	$(OPENLIBM_DIR)/s_tanh.c

OPENLIBM_FLOAT = \
	$(OPENLIBM_DIR)/e_rem_pio2f.c \
	$(patsubst %.c, %f.c, $(OPENLIBM_DOUBLE))


OPENLIBM_SRCS = $(OPENLIBM_DOUBLE) $(OPENLIBM_FLOAT)
