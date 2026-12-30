from test_support import *

#  A modulus of 2**64 must be mapped to xsd:unsignedLong

exec_cmd('ada2wsdl',
         ['-f', '-Pwmod_main',
          '-a', 'http://localhost:7719', 'wmod.ads', '-o', 'wmod.wsdl'],
         output_file='ada2wsdl.res')
grep('ada2wsdl.res', None, ['new type', 'derived'])

print('=========== wsdl')
grep('wmod.wsdl', None, ['<xsd:'])

exec_cmd('wsdl2aws',
         ['-q', '-f', '-cb', '-types', 'wmod', 'wmod.wsdl'])

build_and_run('wmod_main')
