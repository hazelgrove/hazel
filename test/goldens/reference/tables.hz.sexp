(() ()
 (("[(name=String, age=Int, quiz1=Int, quiz2=Int, quiz3=Int, quiz4=Int, final=Int)]"
   ("^^table([(name=\"Alice\", age=12, quiz1=8, quiz2=9, quiz3=7, quiz4=8, final=87), (name=\"Bob\", age=17, quiz1=6, quiz2=8, quiz3=8, quiz4=7, final=85), (name=\"Alice\", age=13, quiz1=9, quiz2=10, quiz3=8, quiz4=8, final=90), (name=\"Charlie\", age=14, quiz1=7, quiz2=9, quiz3=9, quiz4=6, final=77), (name=\"Bob\", age=18, quiz1=10, quiz2=6, quiz3=6, quiz4=6, final=93)])"))
  ([Int] ("[87, 85, 90, 77, 93]")) ([?] ("[8.0, 7.25, 8.75, 7.75, 7.0]"))
  (?
   ("^^table([(player=\"Aria\", score=1200), (player=\"Cleo\", score=1500)])"))
  (? ("^^table([(player=\"Dana\", score=700)])")) (? ("[900, 1300]"))
  ("[(String, Int)]"
   ("[(\"bear\", 1), (\"deer\", 3), (\"fox\", 4), (\"moose\", 1), (\"owl\", 3), (\"rabbit\", 5), (\"raccoon\", 2), (\"wolf\", 1)]"))
  ("[(name=String, age=Int, quiz1=Int, quiz2=Int, quiz3=Int, quiz4=Int, final=Int)]"
   ("^^table([(name=\"Alice\", age=12, quiz1=8, quiz2=9, quiz3=7, quiz4=8, final=87), (name=\"Bob\", age=17, quiz1=6, quiz2=8, quiz3=8, quiz4=7, final=85), (name=\"Alice\", age=13, quiz1=9, quiz2=10, quiz3=8, quiz4=8, final=90), (name=\"Charlie\", age=14, quiz1=7, quiz2=9, quiz3=9, quiz4=6, final=77), (name=\"Bob\", age=18, quiz1=10, quiz2=6, quiz3=6, quiz4=6, final=93)])"))))
