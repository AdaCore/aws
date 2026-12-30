from test_support import *

# The first service uses the types of the package Pages, the second one is the
# same without Ada spec.

with open("site.wsdl", "w") as f:
    f.write(open("pages.wsdl").read().replace("Pages", "Site"))

exec_cmd("wsdl2aws", ["-q", "-f", "-cb", "-spec", "pages", "pages.wsdl"])
exec_cmd("wsdl2aws", ["-q", "-f", "site.wsdl"])

build_and_run("any_uri")
