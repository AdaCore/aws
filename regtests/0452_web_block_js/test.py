from test_support import *

import shutil

#  The JavaScript runtime to test is the one of the AWS tree

shutil.copytree(
    os.path.join(os.environ["REGTESTS_DIR"], "..", "web_elements", "javascripts"),
    "we_js"
)

build_and_run('wb_js')
