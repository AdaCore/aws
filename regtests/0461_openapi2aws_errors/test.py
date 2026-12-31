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
INT = {"type": "integer", "format": "int32"}


def run(title, content, options=[]):
    with open("doc.json", "w") as f:
        f.write(content)
    exec_cmd("openapi2aws", options + ["doc.json"], output_file="tool.out",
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

check("version", ["openapi"], "3.2.0")
check("version 3.0", ["openapi"], "3.0.3")
check("no path", ["paths"])
check("wrong paths", ["paths"], [])
check("title", ["info", "title"], "1 service")
check("empty title", ["info", "title"], "")
check("server variable", ["servers"], [{"url": "http://{host}/"}])
check("path", ["paths"], {"get": DOC["paths"]["/get"]})
check("path item", ["paths", "/get"], 1)

check("no operationId", OP + ["operationId"])
check("operationId", OP + ["operationId"], "get-order")
check("method", ["paths", "/get"], {"trace": DOC["paths"]["/get"]["post"]})
check("body reference", OP + ["requestBody"], {"$ref": "#/a"})
check("optional body", OP + ["requestBody", "required"])
check("body type", OP + ["requestBody", "content"], {"text/xml": {}})
check("body", BODY, {"type": "integer"})
check("body name", OP + ["requestBody", "x-body-name"], "Id")
check("wrong body name", OP + ["requestBody", "x-body-name"], "a.b")
check("body name type", OP + ["requestBody", "x-body-name"], 1)
check("no response", OP + ["responses"], {})
check("responses", OP + ["responses"], {"200": OK, "204": OK})
check("status", OP + ["responses"], {"206": OK})
check("status range", OP + ["responses"], {"2XX": OK})
check("only errors", OP + ["responses"], {"404": OK})
check("missing responses", OP + ["responses"])
check("no content", OP + ["responses"], {"200": OK})
check("response reference", OP + ["responses"], {"200": {"$ref": "#/a"}})

check("optional", BODY + ["required"])
check("no type", ID, {})
check("types", ID, {"type": ["integer", "null"]})
check("null", ID, {"type": "null"})
check("boolean schema", ID, True)
check("oneOf", ID, {"oneOf": [INT, {"type": "string"}]})
check("oneOf null", ID, {"oneOf": [INT, {"type": "null"}]})
check("allOf", ID, {"allOf": [{"$ref": "#/components/schemas/Order"}, INT]})
check("map", ID, {"type": "object", "additionalProperties": INT})
check("minimum", ID, {"type": "integer", "minimum": 1.5, "maximum": 2})
check("wrong minimum", ID, {"type": "integer", "minimum": "1"})
check("unnamed array", ID, {"type": "array", "items": {"type": "string"}})
check("unnamed object", ID, {"type": "object"})
check("unnamed enum", ID, {"type": "string", "enum": ["A"]})
check("external", ID, {"$ref": "types.json#/Id"})
check("unknown", ID, {"$ref": "#/components/schemas/Id"})

Q = {"name": "Q", "in": "query", "required": True, "schema": INT}


def check_param(title, path="/get", shared=None, **args):
    """Check with parameter Q changed by args"""
    doc = copy.deepcopy(DOC)
    param = {**Q, **{k.strip("_"): v for k, v in args.items()}}
    item = doc["paths"].pop("/get")
    item["post"]["parameters"] = [
        {k: v for k, v in param.items() if v is not None}]
    if shared:
        item["parameters"] = shared
    doc["paths"][path] = item
    run("parameter: " + title, json.dumps(doc))


check_param("valid")
check_param("path", path="/get/{Q}", in_="path")
check_param("shared", path="/get/{A}",
            shared=[{**Q, "name": "A", "in": "path"}, {**Q, "schema": {}}])
check_param("header", in_="header")
check_param("optional header", in_="header", required=False)
check_param("ignored header", in_="header", name="Accept")
check_param("no name", name=None)
check_param("no schema", schema=None)
check_param("optional", required=None)
check_param("style", style="deepObject")
check_param("same name", name="id")
check_param("not an identifier", name="a-b")
check_param("wrong name", name="a.b")
check_param("name used by the client", name="connection")
check_param("list", schema={"type": "array", "items": INT})
check_param("no explode", schema={"type": "array", "items": INT},
            explode=False)
check_param("record", schema={"$ref": "#/components/schemas/Order"})
check_param("not in path", in_="path")
check_param("not described", path="/get/{A}")
check_param("shared not described", path="/get/{A}", shared=[Q])

check("additional", ORDER + ["additionalProperties"], {"type": "string"})
check("name", ORDER, {"type": "object", "required": ["first-name"],
                      "properties": {"first-name": {"type": "string"}}})
check("same name", ORDER, {"type": "object",
                           "properties": {"a-b": INT, "a_b": INT}})
check("reserved word", ORDER, {"type": "object", "required": ["type"],
                               "properties": {"type": {"type": "string"}}})
check("recursive", NAME, {"$ref": "#/components/schemas/Order"})
check("enum", ORDER, {"type": "string", "enum": ["a", "b c"]})
check("wrong enum", ORDER, {"type": "string", "enum": ["a", "A"]})
check("no items", ORDER, {"type": "array"})
check("size", ORDER, {"type": "array", "items": {"type": "string"},
                      "maxItems": 4})
check("matrix", SCHEMAS,
      {"Order": {"type": "array", "items": {"$ref": "#/components/schemas/A"}},
       "A": {"type": "array", "items": {"type": "string"}}})
for pattern in ("^[a-z]+$", "a", "^(a|b)c\\.$",
                "^\\d$", "^a{2}$", "^a|b$", "(?:a)", "[", "^$"):
    check("pattern " + pattern, ORDER, {"type": "string", "pattern": pattern})
check("constraint", NAME, {"type": "string", "maxLength": 5})

#  With -skip the operations not supported are ignored

doc = copy.deepcopy(DOC)
doc["paths"]["/other"] = copy.deepcopy(DOC["paths"]["/get"])
doc["paths"]["/other"]["post"]["operationId"] = "Other"
doc["paths"]["/get"]["post"]["requestBody"]["content"] = {"text/xml": {}}
run("no skip", json.dumps(doc))
run("skip", json.dumps(doc), ["-skip"])
del doc["paths"]["/other"]
run("skip all", json.dumps(doc), ["-skip"])
