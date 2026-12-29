############################################################################
#                              Ada Web Server                              #
#                                                                          #
#                     Copyright (C) 2003-2024, AdaCore                     #
#                                                                          #
#  This is free software;  you can redistribute it  and/or modify it       #
#  under terms of the  GNU General Public License as published  by the     #
#  Free Software  Foundation;  either version 3,  or (at your option) any  #
#  later version.  This software is distributed in the hope  that it will  #
#  be useful, but WITHOUT ANY WARRANTY;  without even the implied warranty #
#  of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU     #
#  General Public License for  more details.                               #
#                                                                          #
#  You should have  received  a copy of the GNU General  Public  License   #
#  distributed  with  this  software;   see  file COPYING3.  If not, go    #
#  to http://www.gnu.org/licenses for a complete copy of the license.      #
############################################################################

ifndef VERBOSE_MAKE
.SILENT:
endif

#  BLD_DIR : root build directory
#  TGT_DIR : target directory
#  PRJ_DIR : project directory
#  STP_DIR : setup directory
#  KND_DIR : kind dir, the debug or release dir
#  CMN_DIR : directory for common generated files

BLD_DIR := $(CURDIR)
SRC_DIR := $(CURDIR)

#  NOTE: You should not have to change this makefile. Configuration options
#  can be changed in makefile.conf

include $(SRC_DIR)/makefile.conf
#  default setup

include $(SRC_DIR)/makefile.checks
#  consistency checks

TGT_DIR := $(BLD_DIR)/$(TARGET)
PRJ_DIR := $(TGT_DIR)/projects
STP_DIR := $(TGT_DIR)/setup
CMN_DIR := $(TGT_DIR)/common

ifeq ($(DEBUG), true)
MAKE_OPT	=
KND_DIR		= $(TGT_DIR)/debug
else
MAKE_OPT	= -s
KND_DIR		= $(TGT_DIR)/release
endif

# Target dir

ifeq ($(ISOOT), true)
OOTDIR := /$(TARGET)
else
OOTDIR := /$(TARGET)
endif

# Add path to generated project files
export GPR_PROJECT_PATH := $(PRJ_DIR)$(PSEP)$(GPR_PROJECT_PATH)

LIBAWS_TYPES := static

ifeq (${ENABLE_SHARED},true)
   LIBAWS_TYPES += relocatable static-pic
endif

#  The AWS library of the tools (tools/tools.gpr with "aws"): the one of
#  this tree, found first (-aP comes before GPR_PROJECT_PATH) and built
#  before them, or the one installed (AWS_LIB=installed: found through
#  GPR_PROJECT_PATH, not built here). The GPR tools are run on tools.gpr
#  from its directory: the current directory is searched for the projects
#  first, here it would be the aws.gpr of the tree.

TOOLS_GPR := cd tools &&

ifeq (${AWS_LIB}, installed)
TOOLS_GPROPTS :=
TOOLS_LIB_NATIVE :=
TOOLS_LIB_CROSS :=
else
TOOLS_GPROPTS := -aP$(SRC_DIR)
TOOLS_LIB_NATIVE := build-lib-native
TOOLS_LIB_CROSS := build-lib-cross
endif

#############################################################################
#  NO NEED TO CHANGE ANYTHING PAST THIS POINT
#############################################################################

all: build

ifeq ($(strip $(findstring mingw32, $(HOST))),mingw32)
  ifeq ($(PYTHON),python3)
    # use `python` on Windows because we don't have `python3` there
    FINAL_PYTHON = python
  else
    # use overwrited python
    FINAL_PYTHON = $(PYTHON)
  endif
else
  # Fallback to whatever $(PYTHON) was originally set in makefile.conf
  FINAL_PYTHON = $(PYTHON)
endif

ALL_OPTIONS	= $(MAKE_OPT) SOCKET="$(SOCKET)" XMLADA="$(XMLADA)" \
	EXEEXT="$(EXEEXT)" LDAP="$(LDAP)" DEBUG="$(DEBUG)" \
	RM="$(RM)" CP="$(CP)" MKDIR="$(MKDIR)" SED="$(SED)" GCC="$(GCC)" \
	GPRBUILD="$(GPRBUILD)" VERBOSE_MAKE="$(VERBOSE_MAKE)" ZLIB="$(ZLIB)" \
	prefix="$(prefix)" ENABLE_SHARED="$(ENABLE_SHARED)" \
	SOEXT="$(SOEXT)" GNAT="$(GNAT)" SSL_DYNAMIC="$(SSL_DYNAMIC)" \
	LIBRARY_TYPE="$(LIBRARY_TYPE)" PYTHON="$(FINAL_PYTHON)" \
	TARGET="$(TARGET)" IS_CROSS=$(IS_CROSS) GPRINSTALL="$(GPRINSTALL)" \
	SRC_DIR="$(SRC_DIR)" BLD_DIR="$(BLD_DIR)" PRJ_DIR=$(PRJ_DIR) \
	TGT_DIR="$(TGT_DIR)" STP_DIR="$(STP_DIR)" KND_DIR="$(KND_DIR)" \
	CMN_DIR="$(CMN_DIR)" ISOOT="$(ISOOT)" PSEP="$(PSEP)" \
	AWS_LIB="$(AWS_LIB)"

build-doc:
	echo ""
	echo "=== Build doc"
	${MAKE} -C docs html latexpdf
	${MAKE} -C templates_parser/docs html latexpdf

run_regtests:
	echo ""
	echo "=== Run regression tests"
	echo ""
	$(MAKE) -C regtests aws_regtests $(ALL_OPTIONS)

force:

#############################################################################
#  Configuration for GNAT Projet Files

MODULES = config include ssl src gps regtests demos

MODULES_SETUP = ${MODULES:%=%_setup} templates_parser_setup

MODULES_INSTALL = ${MODULES:%=%_install}

MODULES_CHECK = ${MODULES:%=%_check}

GALL_OPTIONS := $(ALL_OPTIONS) \
	PRJ_BUILD="$(PRJ_BUILD)" \
	PRJ_XMLADA="$(PRJ_XMLADA)" \
	PRJ_LAL="$(PRJ_LAL)" \
	PRJ_SOCKLIB="$(PRJ_SOCKLIB)" \
	PRJ_LDAP="$(PRJ_LDAP)" \
	PRJ_TARGET="$(PRJ_TARGET)" \
	TP_XMLADA="$(TP_XMLADA)" \
	I_INC="$(I_INC)"

${MODULES_SETUP}: force
	${MAKE} -C ${@:%_setup=%} setup $(GALL_OPTIONS)

${MODULES_INSTALL}: force
	${MAKE} -C ${@:%_install=%} install $(GALL_OPTIONS)

${MODULES_CHECK}: force
	${MAKE} -C ${@:%_check=%} check $(GALL_OPTIONS)

#######################################################################
#  build

#  build awsres tool as needed by wsdl2aws

build-awsres-tool-native: build-lib-native
	$(TOOLS_GPR) $(GPRBUILD) -p $(GPROPTS) $(TOOLS_GPROPTS) $(GPR_STATIC) \
		-XTO_BUILD=awsres.adb tools.gpr

build-tools-native: gen-templates $(TOOLS_LIB_NATIVE)
	$(TOOLS_GPR) $(GPRBUILD) -p $(GPROPTS) $(TOOLS_GPROPTS) $(GPR_STATIC) \
		tools.gpr

build-libs-%:
	$(GPRBUILD) -p $(GPROPTS) \
		-XLIBRARY_TYPE=$* -XXMLADA_BUILD=$* aws.gpr

build-lib-native: ${LIBAWS_TYPES:%=build-libs-%}

build-gps-support: build-lib-native
	$(GPRBUILD) -p $(GPROPTS) $(GPR_STATIC) gps/gps_support.gpr
	${MAKE} -C gps $(GALL_OPTIONS) after-build

ifeq (${AWS_LIB}, installed)
build-native: build-tools-native
else
build-native: build-tools-native build-gps-support
endif

build-tools-cross: gen-templates $(TOOLS_LIB_CROSS)
	$(TOOLS_GPR) $(GPRBUILD) -p --target=$(TARGET) $(GPROPTS) \
		$(TOOLS_GPROPTS) $(GPR_STATIC) tools.gpr

build-libs-cross-%:
	$(GPRBUILD) -p --target=$(TARGET) $(GPROPTS) \
		-XLIBRARY_TYPE=$* -XXMLADA_BUILD=$* aws.gpr

build-lib-cross: ${LIBAWS_TYPES:%=build-libs-cross-%}

build-dynamo:
	make -C config build-dynamo $(ALL_OPTIONS)

#  the templates are generated by awsres, a tool for the host: in a cross
#  build the one found in PATH, otherwise the one built here

ifeq (${IS_CROSS}, true)
gen-templates: force
else
gen-templates: build-awsres-tool-native force
endif
	make -C tools/wsdl2aws-templates \
		gen-templates $(ALL_OPTIONS)

build-cross: build-tools-cross

ifeq (${IS_CROSS}, true)
build: build-cross
else
build: gen-templates build-native
endif

gps: setup
	$(GPS) $(GPROPTS) $(GPR_SHARED) -Paws.gpr &

build-h2: gen-templates build-lib-native
	$(GPRBUILD) -p $(GPROPTS) $(GPR_STATIC) workspace/http2/h2.gpr

#######################################################################
#  clean

clean-libs-%:
	$(GPRCLEAN) $(GPROPTS) -XLIBRARY_TYPE=$* -XXMLADA_BUILD=$* aws.gpr

clean-lib-native: ${LIBAWS_TYPES:%=clean-libs-%}

clean-native: clean-lib-native
	-$(TOOLS_GPR) $(GPRCLEAN) $(GPROPTS) $(TOOLS_GPROPTS) $(GPR_STATIC) \
		tools.gpr
	-$(GPRCLEAN) $(GPROPTS) $(GPR_STATIC) gps/gps_support.gpr

clean-libs-cross-%:
	$(GPRCLEAN) --target=$(TARGET) \
		-XLIBRARY_TYPE=$* -XXMLADA_BUILD=$* aws.gpr

clean-cross: ${LIBAWS_TYPES:%=clean-libs-cross-%}

ifeq (${IS_CROSS}, true)
clean: clean-cross
else
clean: clean-native
endif
	-${MAKE} -C regtests $(GALL_OPTIONS) clean
	-${MAKE} -C docs $(GALL_OPTIONS) clean
	-${RM} -fr $(BDIR)

#######################################################################
#  install

#  AWS_LIB=installed: the library installed is kept (the tools are
#  installed with it, in the same prefix maybe)

install-clean:
ifneq (${AWS_LIB}, installed)
ifneq (,$(wildcard $(TPREFIX)/share/gpr/manifests/aws))
	-$(GPRINSTALL) $(GPROPTS) --uninstall --prefix=$(TPREFIX) aws
endif
endif
ifneq (,$(wildcard $(TPREFIX)/share/gpr/manifests/aws-tools))
	-$(GPRINSTALL) $(GPROPTS) --uninstall --prefix=$(TPREFIX) aws-tools
endif

GPRINST_OPTS=-p -f --prefix=$(abspath $(TPREFIX)) \
	--build-var=LIBRARY_TYPE --build-var=AWS_BUILD

install-libs-%:
	$(GPRINSTALL) $(GPROPTS) $(GPRINST_OPTS) \
		-XLIBRARY_TYPE=$* -XXMLADA_BUILD=$* \
		--build-name=$* aws.gpr

install-lib-native: ${LIBAWS_TYPES:%=install-libs-%}

install-tools-native:
	$(TOOLS_GPR) $(GPRINSTALL) $(GPROPTS) $(TOOLS_GPROPTS) $(GPRINST_OPTS) \
		$(GPR_STATIC) --mode=usage --build-name=static \
		--install-name=aws-tools tools.gpr

ifeq (${AWS_LIB}, installed)
install-native: install-clean install-tools-native
else
install-native: install-clean install-lib-native install-tools-native
endif

install-libs-cross-%:
	$(GPRINSTALL) $(GPROPTS) $(GPRINST_OPTS) \
		--target=$(TARGET) -XLIBRARY_TYPE=$* -XXMLADA_BUILD=$* \
		--build-name=$* aws.gpr

install-lib-cross: ${LIBAWS_TYPES:%=install-libs-cross-%}

install-tools-cross:
	$(TOOLS_GPR) $(GPRINSTALL) $(GPROPTS) $(TOOLS_GPROPTS) $(GPRINST_OPTS) \
		--mode=usage --target=$(TARGET) $(GPROPTS) \
		--install-name=aws-tools tools.gpr

ifeq (${AWS_LIB}, installed)
install-cross: install-clean install-tools-cross
else
install-cross: install-clean install-lib-cross install-tools-cross
endif

ifeq (${IS_CROSS}, true)
install: install-cross
else
install: install-native
endif

#######################################################################

check: $(MODULES_CHECK)

lal_dummy:
	echo "abstract project AWS_LAL is" > $(PRJ_DIR)/aws_lal.gpr
	echo "   for Source_Dirs use ();" >> $(PRJ_DIR)/aws_lal.gpr
	echo "end AWS_LAL;" >> $(PRJ_DIR)/aws_lal.gpr

lal_setup:
	echo 'with "libadalang";' > $(PRJ_DIR)/aws_lal.gpr
	echo "abstract project AWS_LAL is" >> $(PRJ_DIR)/aws_lal.gpr
	echo "   for Source_Dirs use ();" >> $(PRJ_DIR)/aws_lal.gpr
	echo "end AWS_LAL;" >> $(PRJ_DIR)/aws_lal.gpr

gxmlada_dummy:
	echo "abstract project AWS_XMLADA is" > $(PRJ_DIR)/aws_xmlada.gpr
	echo "   for Source_Dirs use ();" >> $(PRJ_DIR)/aws_xmlada.gpr
	echo "end AWS_XMLADA;" >> $(PRJ_DIR)/aws_xmlada.gpr

gxmlada_setup:
	echo 'with "xmlada";' > $(PRJ_DIR)/aws_xmlada.gpr
	echo "abstract project AWS_XMLADA is" >> $(PRJ_DIR)/aws_xmlada.gpr
	echo "   for Source_Dirs use ();" >> $(PRJ_DIR)/aws_xmlada.gpr
	echo "end AWS_XMLADA;" >> $(PRJ_DIR)/aws_xmlada.gpr

setup_dir:
	$(MKDIR) -p $(PRJ_DIR)
	$(MKDIR) -p $(BLD_DIR)
	$(MKDIR) -p $(CMN_DIR)/src

CONFGPR	= $(PRJ_DIR)/aws_config.gpr

ifeq (${SOCKET}, ssl)
SOCKET = openssl
endif

SSL_SUFFIX=$(SOCKET)

ifeq (${SOCKET}, std)
SSL_SUFFIX = dummy
endif

setup_config:
	echo 'abstract project AWS_Config is' > $(CONFGPR)
	echo '   for Source_Dirs use ();' >> $(CONFGPR)
	echo >> $(CONFGPR)
	echo '   type Boolean_Type is ("true", "false");' >> $(CONFGPR)
	echo '   Zlib_Exists : Boolean_Type := "$(ZLIB)";' >> $(CONFGPR)
	echo >> $(CONFGPR)
	echo '   type SOCKET_Type is ("std", "openssl", "gnutls");' \
	  >> $(CONFGPR)
	echo '   SOCKET : SOCKET_Type := "$(SOCKET)";' >> $(CONFGPR)
	echo >> $(CONFGPR)
	echo 'end AWS_Config;' >> $(CONFGPR)

#  Set up all modules to create all the directories. This way it is possible
#  to build AWS using GPS using any settings.

setup_modules: $(MODULES_SETUP)

MSETUP := $(TGT_DIR)/makefile.setup

gen_setup: setup_dir
	echo "prefix=$(prefix)" > $(MSETUP)
	echo "ENABLE_SHARED=$(ENABLE_SHARED)" >> $(MSETUP)
	echo "ZLIB=$(ZLIB)" >> $(MSETUP)
	echo "XMLADA=$(XMLADA)" >> $(MSETUP)
	echo "LAL=$(LAL)" >> $(MSETUP)
	echo "AWS_LIB=$(AWS_LIB)" >> $(MSETUP)
	echo "NETLIB=$(NETLIB)" >> $(MSETUP)
	echo "SOCKET=$(SOCKET)" >> $(MSETUP)
	echo "SSL_DYNAMIC=$(SSL_DYNAMIC)" >> $(MSETUP)
	echo "LDAP=$(LDAP)" >> $(MSETUP)
	echo "DEBUG=$(DEBUG)" >> $(MSETUP)
	echo "PROCESSORS=$(PROCESSORS)" >> $(MSETUP)
	echo "TARGET=$(TARGET)" >> $(MSETUP)
	echo "PRJ_TARGET=$(PRJ_TARGET)" >> $(MSETUP)
	echo "THREAD_SANITIZER=$(THREAD_SANITIZER)" >> $(MSETUP)
	echo "GSOAP=false" >> $(MSETUP)
	echo "SERVER_HTTP2=$(SERVER_HTTP2)" >> $(MSETUP)
	echo "CLIENT_HTTP2=$(CLIENT_HTTP2)" >> $(MSETUP)

setup: gen_setup setup_modules setup_config setup_tp $(GEXT_MODULE)

setup_tp:
	$(MAKE) -C templates_parser setup $(GALL_OPTIONS)
