from test_support import *

exec_cmd("ada2wsdl", ["-q", "-f", "-o", "api.wsdl", "api.ads"])
exec_cmd("wsdl2aws", ["-q", "-f", "api.wsdl"])

build_and_run("enum_xsi_type")
