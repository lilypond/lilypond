\version "2.27.7"

\header {
  texidoc = "Scheme code nested in @code{#@{ @dots{} #@}} can contain
non-ASCII strings, whatever the encodings of the locale and of the input
are.  On each line, both sides should be the same."
}

#(use-modules (ice-9 binary-ports) (ice-9 iconv))

% Simulate a locale that isn't Unicode-aware while the Scheme code is read.
#(define saved-encoding (fluid-ref %default-port-encoding))
#(fluid-set! %default-port-encoding "ASCII")

#(define from-file #{ \markup #(string-append "bööh " "ş · Ж") #})

% Input in another encoding, as from a Latin-1 console.
#(define from-latin-1
   (let ((port (open-bytevector-input-port
                (string->bytevector
                 "#{ \\markup #(string-append \"bööh\" \"\") #}"
                 "ISO-8859-1"))))
     (set-port-encoding! port "ISO-8859-1")
     (set-port-filename! port "latin-1")
     (eval (read port) (current-module))))

#(fluid-set! %default-port-encoding saved-encoding)

\markup \column {
  \line { "bööh ş · Ж" "=" #from-file }
  \line { "bööh" "=" #from-latin-1 }
}
