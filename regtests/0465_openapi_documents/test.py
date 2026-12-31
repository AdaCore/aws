from test_support import *


def run(args):
    exec_cmd("openapi2aws", args, output_file="tool.out", ignore_error=True)

    for line in open("tool.out"):
        if line.startswith(("Error", "Unexpected", "warning")):
            print(line, end="", flush=True)


run(["-skip", "-s", "Pets", "pets.json"])
run(["notes.json"])

build_and_run("openapi_documents")
