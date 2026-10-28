\version "2.27.6"

\header {
  texidoc = "The @code{beamSenzaMisura} context property controls whether
automatic beaming creates beams when @code{timeSignature} is @code{#f}.  In
these tests, its value is printed in the margin."
}

#(ly:set-option 'warning-as-error #t)

testRhythm = {
  \senzaMisuraTimeSignatureX
  \time 1/4
  8 8
  \senzaMisura
  \measure { 8. 16 8 16 16 16 8. 4 }
  \time 1/4
  8 8
}

<<
  \new RhythmicStaff \with {
    instrumentName = "#f"
    beamSenzaMisura = ##f
  } \testRhythm

  \new RhythmicStaff \with {
    instrumentName = "default"
  } \testRhythm

  \new RhythmicStaff \with {
    instrumentName = "#t"
    beamSenzaMisura = ##t
  } \testRhythm
>>
