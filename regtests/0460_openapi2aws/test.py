from test_support import *


def run(tool, args):
    exec_cmd(tool, args, output_file="tool.out", ignore_error=True)
    print(open("tool.out").read(), end="")


run("ada2openapi", ["-q", "-f", "-P", "shop.gpr", "-a", "http://localhost/v1",
                    "-o", "shop.json", "shop.ads"])
run("openapi2aws", ["-q", "-cb", "-types", "shop",
                    "-spec", "shop", "shop.json"])
run("ada2wsdl", ["-q", "-f", "-P", "shop.gpr", "-o", "shop.wsdl", "shop.ads"])
run("wsdl2aws", ["-q", "-f", "-cb", "-types", "shop",
                 "-spec", "shop", "shop.wsdl"])

run("openapi2aws", ["-q", "points.json"])

build_and_run("main")
