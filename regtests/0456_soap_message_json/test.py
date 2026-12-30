from test_support import *

#  JSON encoding and decoding of the SOAP objects

exec_cmd('wsdl2aws', ['-q', '-f', 'orders.wsdl'])

build_and_run('soap_json')
