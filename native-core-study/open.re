let pattern = Backend.compile(true);
let matches = (src, s) =>
  Option.map(pattern(src), ~f=re => Ecma_regex.search(re, s));
let replace = (src, s, by) =>
  Option.map(pattern(src), ~f=re => {
    let replacement = String.concat(~sep="$$", String.split(by, ~on='$'));
    Ecma_regex.replace(~replacement, re, s);
  });
let search = (src, s, start) =>
  Option.map(pattern(src), ~f=re =>
    switch (Backend.offset(re, s, utf16_of_grapheme(s, start))) {
    | None => -1
    | Some(i) => grapheme_of_utf16(s, i)
    }
  );

module C = Corvus_regex_ecma262;
let matches = Backend.corvus
  ? (src, s) => Option.map(Backend.pattern(src), ~f=re => C.is_match(re, s))
  : matches;
let replace = Backend.corvus
  ? (src, s, by) => Option.map(Backend.pattern(src), ~f=re =>
      C.replace(re, s, String.concat(~sep="$$", String.split(by, ~on='$'))))
  : replace;
let search = Backend.corvus
  ? (src, s, start) => Option.map(Backend.pattern(src), ~f=re =>
      switch (Backend.at(re, s, start)) {
      | None => -1
      | Some(i) => grapheme_of_utf16(s, i)
      })
  : search;
