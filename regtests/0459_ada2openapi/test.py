from test_support import *


def generate(output, options):
    exec_cmd("ada2openapi", ["-q", "-P", "api.gpr", "-o", output]
             + options + ["api.ads"],
             output_file="tool.out", ignore_error=True)
    print(open("tool.out").read(), end="")


generate("api.json", ["-a", "http://localhost:8080/v1"])
print(open("api.json").read())

# An existing document is not replaced unless -f is used

generate("api.json", [])
generate("api.json", ["-f", "-noenum", "-s", "My API", "-api-version", "2.1"])

for line in open("api.json"):
    if any(s in line for s in ('"title": "My', '"version"', "servers",
                               "/My", "enum", "Color")):
        print(line, end="")

# Nothing is generated if the spec has an unsupported construct

exec_cmd("ada2openapi", ["-q", "-o", "wrong.json", "wrong.ads"],
         output_file="tool.out", ignore_error=True)
print(open("tool.out").read(), end="")
print(os.path.exists("wrong.json"))
