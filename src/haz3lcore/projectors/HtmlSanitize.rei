/* What an HTML value may put on the page: known elements and attributes,
   from lists of what is allowed. Nothing drawn can run code or load anything
   from outside of the page. HazelDOM asks here for every name and value. */

type tag =
  | Html(string)
  /* Created in the SVG namespace. */
  | Svg(string);

/* The element to create for a tag, or None if it is not allowed. */
let classify_tag: string => option(tag);

/* The attribute to set, its name in the spelling of the standard, or why it
   is refused. The tag is that of the element it is for. */
let check_attr:
  (~tag: string, string, string) => result((string, string), string);
