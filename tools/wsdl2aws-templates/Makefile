############################################################################
#                              Ada Web Server                              #
#                                                                          #
#                    Copyright (C) 2022-2023, AdaCore                      #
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

$(CMN_DIR)/src:
	mkdir -p $(CMN_DIR)/src

#  awsres must run on the host: in a cross build the one found in PATH

ifeq ($(IS_CROSS), true)
AWSRES ?= awsres
else
AWSRES ?= $(KND_DIR)/static/tools/awsres
endif

gen-templates: $(CMN_DIR)/src
ifeq ($(IS_CROSS), true)
	@command -v $(AWSRES) > /dev/null || \
	  { echo "$(AWSRES) not found in PATH: a host awsres is needed"; exit 1; }
endif
	$(AWSRES) \
	  -r wsdl2aws_templates \
	  -o $(CMN_DIR)/src \
	  *.tad[sb] *.macros
