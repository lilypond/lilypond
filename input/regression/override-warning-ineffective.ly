\version "2.27.7"

\header {
  texidoc = "Overrides at @code{Voice} level don't reach grobs engraved at outer levels,
like @code{Staff} level.  A warning gets generated for using @code{\override
TimeSignature} here."
}

\layout { ragged-right = ##t }

#(ly:set-option 'warning-as-error #t)
#(ly:expect-warning (ly:translate-cpp-warning-scheme "No %s in %s, did you mean %s.%s ?")
                    "TimeSignature" "Voice" "Staff" "TimeSignature")

{ \override TimeSignature.color = #red \time 2/2 c'1 }
