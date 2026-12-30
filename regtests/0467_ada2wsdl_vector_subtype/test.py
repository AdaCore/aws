from test_support import *


def types(spec):
    # Display the types found in the WSDL generated for spec
    wsdl = spec + ".wsdl"
    exec_cmd("ada2wsdl", ["-q", "-f", "-o", wsdl, spec + ".ads"])

    print("==", spec, flush=True)

    with open(wsdl) as f:
        for line in f:
            if "<xsd:" in line:
                print(line.strip(), flush=True)


types("items")
types("api")

exec_cmd("wsdl2aws", ["-q", "-f", "items.wsdl"])

build_and_run("vector_subtype")
