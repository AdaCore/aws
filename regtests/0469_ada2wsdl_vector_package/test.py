from test_support import *


def types(wsdl):
    # Display the types found in the WSDL
    with open(wsdl) as f:
        for line in f:
            if "<xsd:" in line:
                print(line.strip(), flush=True)


exec_cmd("ada2wsdl", ["-q", "-f", "-o", "api.wsdl", "api.ads"])
types("api.wsdl")

# The enumerations are described as strings

print("== noenum", flush=True)
exec_cmd("ada2wsdl", ["-q", "-f", "-noenum", "-o", "noenum.wsdl", "api.ads"])
types("noenum.wsdl")

print("== call", flush=True)
exec_cmd("wsdl2aws", ["-q", "-f", "api.wsdl"])

build_and_run("vector_package")
