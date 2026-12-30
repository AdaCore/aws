from test_support import *

# The first service uses the types of the package Pages, the second one is the
# same without Ada spec, with a component whose type is derived from xsd:anyURI
# and a parameter whose type is derived from xsd:string.

with open("site.wsdl", "w") as f:
    f.write(
        open("pages.wsdl")
        .read()
        .replace("Pages", "Site")
        .replace('"Where" type="xsd:anyURI"', '"Where" type="n1:Address"')
        .replace('"Base" type="xsd:anyURI"', '"Base" type="n1:Base"')
        .replace(
            '<xsd:complexType name="Links">',
            '<xsd:simpleType name="Address">'
            '<xsd:restriction base="xsd:anyURI"/>'
            '</xsd:simpleType>'
            '<xsd:simpleType name="Base">'
            '<xsd:restriction base="xsd:string"/>'
            '</xsd:simpleType>'
            '<xsd:complexType name="Links">',
        )
    )

exec_cmd("wsdl2aws", ["-q", "-f", "-cb", "-spec", "pages", "pages.wsdl"])
exec_cmd("wsdl2aws", ["-q", "-f", "site.wsdl"])

build_and_run("any_uri")
