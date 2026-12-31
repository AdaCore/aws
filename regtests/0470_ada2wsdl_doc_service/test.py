from test_support import *

# The name of the service is not the one of the package, either because of the
# option -s or because the package is a child unit.

for name, options in (("default", []), ("store", ["-s", "Store"])):
    wsdl = name + ".wsdl"
    exec_cmd("ada2wsdl", ["-q", "-f", "-doc", "-lit", "-o", wsdl]
             + options + ["shop-orders.ads"])

    print("==", name, flush=True)

    with open(wsdl) as f:
        for line in f:
            if "xmlns:n1" in line or "targetNamespace" in line \
               or "<wsdl:part " in line:
                print(line.strip(), flush=True)

    exec_cmd("wsdl2aws", ["-q", "-f", wsdl])

print("== call", flush=True)
build_and_run("doc_service")
