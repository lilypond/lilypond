\version "2.27.7"

\header {
  texidoc = "Scheme code nested in @code{#@{ @dots{} #@}} can contain
non-ASCII strings, whatever the encodings of the locale and of the input
are.  Non-ASCII text before it doesn't keep it from using local variables.
On each line, both sides should be the same."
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

% Local variables are only available in closures, which are found by their byte
% offsets.
#(define after-string
   (let ((x "x") (y "y"))
     #{ \markup { "böö ş Ж 𝄞" #x "ü" #(string-append x y) } #}))

#(define after-scheme
   (let ((x "ö") (y "Ж"))
     #{ \markup { #(string-append x "ş𝄞") #y #(string-append y "ü" x) #x } #}))

#(define after-comment
   (let ((x "x"))
     #{ \markup { % böö Ж
          #x %{ ş𝄞 %} #(string-append x "ü") } #}))

#(define after-identifier
   (let ((ö "x") (ж "y"))
     #{ \markup { "ş" #ö #(string-append ж ö) } #}))

#(define after-splice
   (let ((x "x") (l '("ö" "Ж")))
     #{ \markup \line { "ş" #@l #(string-append x "ü") } #}))

#(define after-nested
   (let ((x "x"))
     #{ \markup {
          "ö"
          #(let ((z "Ж")) #{ \markup { "ş" #z #(string-append x z "ü") } #})
          #x
        } #}))

#(fluid-set! %default-port-encoding saved-encoding)

\markup \column {
  \line { "bööh ş · Ж" "=" #from-file }
  \line { "bööh" "=" #from-latin-1 }
  \line { "böö ş Ж 𝄞 x ü xy" "=" #after-string }
  \line { "öş𝄞 Ж Жüö ö" "=" #after-scheme }
  \line { "x xü" "=" #after-comment }
  \line { "ş x yx" "=" #after-identifier }
  \line { "ş ö Ж xü" "=" #after-splice }
  \line { "ö ş Ж xЖü x" "=" #after-nested }
}
