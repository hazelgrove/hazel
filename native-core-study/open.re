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
