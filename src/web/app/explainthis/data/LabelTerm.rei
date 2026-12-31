let labels: string => ExplainThisForm.group;
/* The label of a module path or member access; [what] names the sort of
   member, e.g. "type member". */
let module_member: (string, ~what: string) => ExplainThisForm.group;
