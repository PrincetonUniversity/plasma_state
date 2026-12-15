# Makefile include file for generic GCC
#

ifndef MAKE_SO
	MAKE_SO = 0
endif
ifndef DEBUG
	DEBUG = 0
endif

ifeq ($(MAKE_SO),1)
	FPIC := -fPIC
endif
ifeq ($(MAKE_SO),TRUE)
	FPIC := -fPIC
endif

AR = ar rcs

# Machine-specific options (optimization level, -march/-mtune, ...) are not set here, since this
# is the generic environment and its libraries must run on any x86-64 host.  Set them locally in
# the environment variable PLASMA_STATE_LOCAL_FLAGS before running make, for example
#   export PLASMA_STATE_LOCAL_FLAGS="-O3 -march=znver2 -mtune=znver2"
# They are appended to the optimized Fortran, C and C++ flags (a later -O overrides -O2) and are
# not used in debug builds.
PLASMA_STATE_LOCAL_FLAGS ?=

# Fortran flags
FFLAGS_OPT = -c -g -O2 -m64 -ffpe-trap=invalid,zero,overflow -fdollar-ok $(FPIC) $(PLASMA_STATE_LOCAL_FLAGS)
FFLAGS_DBG = -c -g -O0 -m64 -ffpe-trap=invalid,zero,overflow -fdollar-ok $(FPIC)
ifeq ($(DEBUG),0)
	FFLAGS = $(FFLAGS_OPT)
else
	FFLAGS = $(FFLAGS_DBG)
endif
MPI_FFLAGS = $(FFLAGS)

FPP = -cpp
MFLAG = -J

L_FLIBS = -L$(FLIBROOT)/lib -lgfortran -lm


# C/C++ flags
CFLAGS_OPT = -c -g -O2 -m64 $(FPIC) $(PLASMA_STATE_LOCAL_FLAGS)
CFLAGS_DBG = -c -g -O0 -m64 $(FPIC)
CXXFLAGS_OPT = -c -g -O2 -m64 $(FPIC) $(PLASMA_STATE_LOCAL_FLAGS)
CXXFLAGS_DBG = -c -g -O0 -m64 $(FPIC)
ifeq ($(DEBUG),0)
	CFLAGS = $(CFLAGS_OPT)
	CXXFLAGS = $(CXXFLAGS_OPT)
else
	CFLAGS = $(CFLAGS_DBG)
	CXXFLAGS = $(CXXFLAGS_DBG)
endif

CPP = -cpp

L_CLIBS = -L$(FLIBROOT)/lib -lstdc++ -lgcc_s -lgcc


# For readline etc
L_EDIT = -L/usr/lib64 -lreadline -lhistory -ltermcap


# Default include directories
FINCL :=
CINCL :=


# Default definitions
FDEFS := -D__LINUX -D__UNIX -D__F90
CDEFS := -D__LINUX

FDEFS := $(FDEFS) -D__NOMDSPLUS
CDEFS := $(CDEFS) -D__NOMDSPLUS
