(*requires: [n >= 0]*)
let rec fac n = 
  if n = 0 then 1
  else n * fac( n - 1);;