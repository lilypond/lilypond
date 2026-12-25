\version "2.27.7"

\header {
  texidoc = "Scheme code nested in @code{#@{ @dots{} #@}} can contain UTF-8
strings, whatever the locale's encoding is.  Both lines should be the same."
}

% Simulate a locale that isn't Unicode-aware while the Scheme code is read.
#(define saved-encoding (fluid-ref %default-port-encoding))
#(fluid-set! %default-port-encoding "ASCII")
#(define nested #{ \markup #(string-append "bööh " "ş · Ж") #})
#(fluid-set! %default-port-encoding saved-encoding)

\markup \column {
  "bööh ş · Ж"
  #nested
}
