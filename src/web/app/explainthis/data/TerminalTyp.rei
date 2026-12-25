let int: ExplainThisForm.group;
let sint: ExplainThisForm.group;
let nat: ExplainThisForm.group;
let float: ExplainThisForm.group;
let bool: ExplainThisForm.group;
let str: ExplainThisForm.group;
let void: ExplainThisForm.group;
/* `is_variable`: a type variable, as `poly` binds one, and not an alias. */
let var: (~is_variable: bool, string) => ExplainThisForm.group;
