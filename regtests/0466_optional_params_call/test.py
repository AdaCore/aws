from test_support import *

exec_cmd("wsdl2aws", ["-q", "-f", "optional.wsdl"])

build_and_run("optional_params")
