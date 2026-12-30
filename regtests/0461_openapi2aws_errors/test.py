import copy
import json
from test_support import *

#  Check the errors reported by openapi2aws. Each document is the following
#  one with a single difference.

DOC = {
    "openapi": "3.1.0",
    "info": {"title": "Orders", "version": "1.0"},
    "servers": [{"url": "http://localhost:8080/v1"}],
    "paths": {
        "/get": {
            "post": {
                "operationId": "Get",
                "requestBody": {
                    "required": True,
                    "content": {
                        "application/json": {
                            "schema": {
                                "type": "object",
                                "required": ["Id"],
                                "properties": {
                                    "Id": {"type": "integer"}}}}}},
                "responses": {
                    "200": {
                        "description": "Success",
                        "content": {
                            "application/json": {
                                "schema": {
                                    "$ref": "#/components/schemas/Order"}}}},
                    "default": {"description": "Error"}}}}},
    "components": {
        "schemas": {
            "Order": {
                "type": "object",
                "required": ["Name"],
                "properties": {"Name": {"type": "string"}}}}}}

OP = ["paths", "/get", "post"]
BODY = OP + ["requestBody", "content", "application/json", "schema"]
ID = BODY + ["properties", "Id"]
SCHEMAS = ["components", "schemas"]
ORDER = SCHEMAS + ["Order"]
NAME = ORDER + ["properties", "Name"]
OK = {"description": "Success"}


def run(title, content):
    with open("doc.json", "w") as f:
        f.write(content)
    exec_cmd("openapi2aws", ["doc.json"], output_file="tool.out",
             ignore_error=True)
    print("* " + title)
    for line in open("tool.out"):
        if line.startswith(("Error", "Unexpected", "warning")):
            print("  " + line, end="")


def check(title, path, value=None):
    """Set the value at the given path, None to remove it"""
    doc = copy.deepcopy(DOC)
    node = doc
    for name in path[:-1]:
        node = node[name]
    if value is None:
        del node[path[-1]]
    else:
        node[path[-1]] = value
    run(title, json.dumps(doc))


run("valid", json.dumps(DOC))
run("not JSON", '{"openapi": ')
run("text after", json.dumps(DOC) + "{}")
run("duplicate", '{"openapi": "3.1.0", "openapi": "3.1.0"}')
run("array", "[]")

check("version", ["openapi"], "3.0.3")
check("no path", ["paths"])
check("wrong paths", ["paths"], [])
check("title", ["info", "title"], "1 service")
check("server variable", ["servers"], [{"url": "http://{host}/"}])
check("path", ["paths"], {"get": DOC["paths"]["/get"]})
check("path item", ["paths", "/get"], 1)
check("shared parameters", ["paths", "/get", "parameters"], [])

check("no operationId", OP + ["operationId"])
check("operationId", OP + ["operationId"], "get-order")
check("parameters", OP + ["parameters"], [{"name": "Id", "in": "query"}])
check("body reference", OP + ["requestBody"], {"$ref": "#/a"})
check("optional body", OP + ["requestBody", "required"])
check("body type", OP + ["requestBody", "content"], {"text/xml": {}})
check("body", BODY, {"type": "integer"})
check("no response", OP + ["responses"], {})
check("responses", OP + ["responses"], {"200": OK, "204": OK})
check("status", OP + ["responses"], {"201": OK})
check("no content", OP + ["responses"], {"200": OK})
check("response reference", OP + ["responses"], {"200": {"$ref": "#/a"}})

check("optional", BODY + ["required"])
check("no type", ID, {})
check("types", ID, {"type": ["integer", "null"]})
check("null", ID, {"type": "null"})
check("boolean schema", ID, True)
check("oneOf", ID, {"oneOf": []})
check("minimum", ID, {"type": "integer", "minimum": 1.5, "maximum": 2})
check("wrong minimum", ID, {"type": "integer", "minimum": "1"})
check("unnamed array", ID, {"type": "array", "items": {"type": "string"}})
check("unnamed object", ID, {"type": "object"})
check("unnamed enum", ID, {"type": "string", "enum": ["A"]})
check("external", ID, {"$ref": "types.json#/Id"})
check("unknown", ID, {"$ref": "#/components/schemas/Id"})

check("additional", ORDER + ["additionalProperties"], {"type": "string"})
check("name", ORDER, {"type": "object", "required": ["first-name"],
                      "properties": {"first-name": {"type": "string"}}})
check("reserved word", ORDER, {"type": "object", "required": ["type"],
                               "properties": {"type": {"type": "string"}}})
check("recursive", NAME, {"$ref": "#/components/schemas/Order"})
check("enum", ORDER, {"type": "string", "enum": ["a", "b c"]})
check("no items", ORDER, {"type": "array"})
check("size", ORDER, {"type": "array", "items": {"type": "string"},
                      "maxItems": 4})
check("matrix", SCHEMAS,
      {"Order": {"type": "array", "items": {"$ref": "#/components/schemas/A"}},
       "A": {"type": "array", "items": {"type": "string"}}})
check("constraint", NAME, {"type": "string", "maxLength": 5})
