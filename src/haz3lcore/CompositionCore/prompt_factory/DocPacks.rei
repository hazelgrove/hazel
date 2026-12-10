type pack = {
  name: string,
  blurb: string,
  body: string,
};
let all: list(pack);
let lookup: string => option(pack);
let topic_lines: string;
let topic_names: list(string);
