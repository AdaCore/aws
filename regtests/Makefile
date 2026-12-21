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

GENERATOR := $(SRC_DIR)/regtests/gen_system_tags.py

# Add project path to generated project files, and the root of the tree
# for the AWS library of the tree. With AWS_LIB=installed the tests use the
# AWS library installed (found through GPR_PROJECT_PATH): the aws.gpr of
# the tree must not be found first.
ifeq ($(AWS_LIB), installed)
GPR_PROJECT_PATH := $(PRJ_DIR)$(PSEP)$(GPR_PROJECT_PATH)
else
GPR_PROJECT_PATH := $(SRC_DIR)$(PSEP)$(PRJ_DIR)$(PSEP)$(GPR_PROJECT_PATH)
endif
export GPR_PROJECT_PATH

build:

define REPLACE_PYTHON
	python -c "import sys; f=open('$(1)','r'); data=f.read(); f.close(); f=open('$(1)','w'); f.write(data.replace('python3', 'python')); f.close()"
endef

patch_python:
ifeq ($(OS),Windows_NT)
	$(call REPLACE_PYTHON,gen_system_tags.py)
	$(call REPLACE_PYTHON,testsuite.py)
endif

$(TGT_DIR)/testsuite.tags: $(TGT_DIR)/makefile.setup $(GENERATOR)
	$(PYTHON) $(GENERATOR) \
		$(TGT_DIR)/makefile.setup \
		$(TGT_DIR)/testsuite.tags 2>/dev/null || \
		(echo "Can not generate system tags. The test are disabled")

setup: patch_python $(TGT_DIR)/testsuite.tags

aws_regtests: patch_python
	test -f $(TGT_DIR)/testsuite.tags \
		|| (echo 'Did you run make setup ?'; exit 1)
	cd $(TGT_DIR) && \
		$(PYTHON) $(SRC_DIR)/regtests/testsuite.py \
			--from-build-dir --target-dir=$(TGT_DIR)

install:

clean:
	-$(RM) -f $(TGT_DIR)/testsuite.tags
	-$(RM) -f testsuite.res testsuite.duration_* *.pyc
	-$(RM) -fr .outputs .build
