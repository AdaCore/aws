import functools
import json
from test_support import *

# Keep the order with the output of the test program
print = functools.partial(print, flush=True)


def run(tool, args):
    exec_cmd(tool, args, output_file="tool.out", ignore_error=True)
    print(open("tool.out").read(), end="")


run("ada2openapi", ["-q", "-f", "orders.ads"])


def body(b):
    schema = b["content"]["application/json"]["schema"]
    return "body:" + (b["x-body-name"] + "=" + schema["$ref"]
                      if "$ref" in schema
                      else ",".join(schema["properties"]))


for path, item in json.load(open("orders.json"))["paths"].items():
    for method, op in item.items():
        print(method.upper(), path, op["operationId"],
              " ".join(p["in"] + ":" + p["name"]
                       for p in op.get("parameters", [])),
              body(op["requestBody"]) if "requestBody" in op else "-")

# The annotations are not used for a SOAP service

run("ada2wsdl", ["-q", "-f", "orders.ads"])
print("orders/" in open("orders.wsdl").read())

run("openapi2aws", ["-q", "-cb", "-spec", "orders", "orders.json"])

build_and_run("rest_routes")

# Wrong annotations

SPEC = """package Wrong is
   type R is record
      I : Integer;
   end record;

   procedure P (A, B : Integer; C : R)
     with Annotate => %s;

   procedure Q (Id : Integer)
     with Annotate => (AWS, REST, "GET /q/{id}");
end Wrong;
"""

for route in ('(AWS, REST, "")', '(AWS, REST)', '(AWS, REST, 1)',
              '(AWS, REST, "/p")', '(AWS, REST, "get /p")',
              '(AWS, REST, "HEAD /p")', '(AWS, REST, "GET p")',
              '(AWS, REST, "GET /p?a")', '(AWS, REST, "GET  /p")',
              '(AWS, REST, "GET /p/{d}")', '(AWS, REST, "GET /p/{}")',
              '(AWS, REST, "GET /p/x{a}")', '(AWS, REST, "GET /p/{a}/{A}")',
              '(AWS, REST, "GET /p/{a}")', '(AWS, REST, "POST /p/{c}")',
              '(AWS, REST, "PUT /q/{a}")', '(AWS, REST, "GET /q/{b}")'):
    with open("wrong.ads", "w") as f:
        f.write(SPEC % route)
    print(route)
    run("ada2openapi", ["-q", "-f", "wrong.ads"])
    run("ada2wsdl", ["-q", "-f", "wrong.ads"])
