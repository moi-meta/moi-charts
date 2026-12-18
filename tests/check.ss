(import (chezscheme) (moi test) (moi-charts scale))

(test-each "Series normalization" [points scale expected]
  [['() 1 '()]
   ['(0 0) 1 '(0 0)]
   ['(2 4) 1/2 '(1/4 1/2)]
   ['(1 2) 3 '(1/2 1)]]
  (expect (series points scale) => expected))

(test "Reject negative samples"
  (expect-raises error? (series '(-1) 0)))
