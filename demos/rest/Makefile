############################################################################
#                              Ada Web Server                              #
#                                                                          #
#                       Copyright (C) 2026, AdaCore                        #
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

include $(BLD_DIR)/$(TARGET)/makefile.setup

GEN = mkdir -p generated && cd generated

ifneq (${XMLADA},false)
all: build_client build_server
else
all:
endif

build_client:
	@echo Generate the REST client from the OpenAPI document
	cd client && $(GEN) && \
	  openapi2aws -q -d -noskel -s Frankfurter ../frankfurter.json
	gprbuild -p $(GPROPTS) client/rates.gpr

ifneq (${LAL},false)
build_server:
	@echo Generate the OpenAPI document and the REST server from the Ada spec
	cd server && $(GEN) && \
	  ada2openapi -q -f -s Exchange -o exchange.json ../exchange.ads && \
	  openapi2aws -q -d -nostub -cb -spec exchange exchange.json
	gprbuild -p $(GPROPTS) server/exchange.gpr
else
build_server:
endif

clean:
	rm -fr client/generated client/obj client/rates
	rm -fr server/generated server/obj server/exchange_server
