# Some notes about usage / implementation

This simple demo is created to quickly build and test the HTTP/2
implementation. It uses the AWS build tree to create the binary. No
need to install.

   $ make build-h2

Run server unsecure:

   $ ./srv

Run secure server:

   $ ./srv 1234

Then send a request to server (non secure):

[1]
  $ curl --http2 http://localhost:1234/toto

  => note that Chrome or Firefox are implementing http2 only
     over secure TLS connection.

  => with curl we can start testing more easily the implementation
     of HTTP/2 with upgrade protocol.

 [2]
   $ curl --verbose --trace - --http2-prior-knowledge \
     -o out http://localhost:1234/toto

Or secure:

[3]
  $ curl --http2 --cacert cert.pem https://localhost:1234/toto

  => will be dealt with later

[4]
  $ curl --trace - --http2-prior-knowledge -o out --data body \
    http://localhost:1234/toto

(a POST request)

-----------------------
[1] non secure requests

In this mode the headers sent are (displayed by srv CB routine):

 1 Host = localhost:1234
 2 User-Agent = curl/7.74.0
 3 Accept = */*
 4 Connection = Upgrade, HTTP2-Settings
 5 Upgrade = h2c
 6 HTTP2-Settings = AAMAAABkAAQCAAAAAAIAAAAA


-----------------------
[2] HTTP/2 - no upgrade as prior knowledge that the server supports it

-----------------------
[3] secure requests

Start srv with port as parameter:

   $ make h2

And then enter into the browser:

   https://localhost:1234/sometext


----------------------------------
Running the testsuite using h2spec

It requires a Go compiler. On GNU/Linux Debian this is provided by the
golang package:

$ sudo apt install golang

$ git clone https://github.com/summerwind/h2spec.git
$ cd h2spec
$ make

A binary named h2spec should be compiled on top directory.

Run AWS server:

$ ./srv 1234

Then on another console run the testsuite:

$ cd h2spec
$ ./h2spec --host 127.0.0.1 --port 1234 --insecure --tls
