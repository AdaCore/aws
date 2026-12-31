import os
from test_support import *


def run(tool, args):
    exec_cmd(tool, args, output_file="tool.out", ignore_error=True)
    print(open("tool.out").read(), end="", flush=True)


run("ada2openapi", ["-q", "-f", "-P", "rest_client.gpr", "catalog.ads"])

# The server and a client, both using the types of the Ada spec

run("openapi2aws", ["-q", "-cb", "-spec", "catalog", "catalog.json"])

# A client created from the document only

run("openapi2aws", ["-q", "-noskel", "-s", "Remote", "catalog.json"])
run("openapi2aws", ["-q", "-nostub", "-s", "Local", "catalog.json"])

print("\n".join(sorted(f for f in os.listdir(".")
                       if f.endswith(("-client.ads", "-server.ads")))),
      flush=True)

build_and_run("rest_client")
