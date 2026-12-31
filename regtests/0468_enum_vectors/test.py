from test_support import *

# The array types are not the same with the document style, so they are
# generated with their own schema root.

for name, options in (("Encoded", []),
                      ("Literal", ["-lit"]),
                      ("Paint", ["-doc", "-lit", "-n", "document"])):
    wsdl = name.lower() + ".wsdl"
    exec_cmd("ada2wsdl", ["-q", "-f", "-s", name, "-o", wsdl]
             + options + ["paint.ads"])
    exec_cmd("wsdl2aws", ["-q", "-f", wsdl])

build_and_run("enum_vectors")
