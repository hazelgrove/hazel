(((48 37
    "Error in term:\
   \n  true\
   \nNature of error: Expecting type Int but got inconsistent type Bool")
  (56 11
    "Error in term:\
   \n  2\
   \nNature of error: Expecting type Bool but got inconsistent type Int")
  (64 5
    "Error in term:\
   \n  { let x = 1; let y = true }\
   \nNature of error: Module is missing members required by its signature: z")
  (71 18
    "Error in term:\
   \n  { let x = 1 }\
   \nNature of error: Module is missing members required by its signature: y")
  (75 59
    "Error in term:\
   \n  \"s\"\
   \nNature of error: Expecting type Int but got inconsistent type String")
  (84 5
    "Error in term:\
   \n  {}\
   \nNature of error: Module is missing members required by its signature: x, y")
  (91 12
    "Error in term:\
   \n  Bool\
   \nNature of error: Type member T is defined as Bool but its signature declares Int")
  (96 23
    "Error in term:\
   \n  let x:Bool\
   \nNature of error: Member x is declared more than once in this signature")
  (99 10
    "Error in term:\
   \n  let (a, b):(Int, Int)\
   \nNature of error: Not a member name: a signature declares members one at a time, each as let name : Type or module Name : Type")
  (102 23
    "Error in term:\
   \n  { let y = 1 }\
   \nNature of error: Module is missing members required by its signature: x")
  (128 20
    "Error in term:\
   \n  default\
   \nNature of error: Module has no member default; its members are empty, push, top")
  (137 16
    "Error in term:\
   \n  Bob\
   \nNature of error: Expecting type { let name:String } but got inconsistent type { let name:String; let email:String }; to leave out its other members, write the signature at the module, e.g. (m : S)"))
 () ())
