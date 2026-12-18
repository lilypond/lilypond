%{ This is where convert-ly traces the file syntax version:
\version "2.27.7"
%}

% This is the fixed version number for the sake of testing deprecation:
\version "2.27.7"

\header {
  texidoc = "Deadlined deprecation warnings become active at the deadline."
}

#(ly:set-option 'warning-as-error)
#(ly:expect-warning (G_ "~a has been replaced with ~a") "\\temporary" "\\extra")

{
  \temporary \override Staff.TimeSignature.color = #red
  \time 4/4
  R1
  \revert Staff.TimeSignature.color
}
