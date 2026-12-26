(( "Error in term:\
  \n  1\
  \nNature of error: \"1\" isn't a valid token"
   "Error in term:\
  \n  1\
  \nNature of error: Argument must be a tuple"
   "Error in term:\
  \n  1\
  \nNature of error: Invalid label"
   "Error in term:\
  \n  `not there`\
  \nNature of error: Unexpected label `not there`; expecting labels x, y"
   "Error in term:\
  \n  `q`\
  \nNature of error: Unexpected label q; expecting labels a, b, c"
   "Error in term:\
  \n  `z`\
  \nNature of error: Unexpected label z; expecting labels a, b, c"
   "Error in term:\
  \n  a\
  \nNature of error: Duplicate label"
   "Error in term:\
  \n  c\
  \nNature of error: Unexpected label c; expecting labels a, b"
   "Error in term:\
  \n  d\
  \nNature of error: Label d not found; the tuple's labels are a, b"
   "Error in term:\
  \n  omit_all_labels(3)\
  \nNature of error: Argument must be a tuple"
   "Error in term:\
  \n  select_labels((a=1, b=2))\
  \nNature of error: Must have 2 or more direct arguments"
   "Error in term:\
  \n  x\
  \nNature of error: Unexpected label x; expecting label point"
   "Error in term:\
  \n  y\
  \nNature of error: Unexpected label y; expecting label point")
 (Pass Pass Pass Pass Pass Pass Pass)
 (("[30, 25, 28]") ("[\"Alice\", \"Bob\", \"Charlie\"]")
  ("(strength=10, agility=8, intelligence=7)") ("(x=1, x=2).x")
  ("(1618033, temperature=22.5, humidity=0.52, sensor_id=\"A17\")")
  ("(a=1, b=2)") ("(1, 2)") ("(3, c=4)") ("(_=4)") ("(1, \"str\", true, 4)")
  ("(_=1)") ("(1, 2):(x=Int, y=Int)") (?)))
