open Zipper;
open Util;
open Poly;

/* After retype, cursor is at end of last line with no selection.
 * Move back to start of first line, then select forward to end of
 * last line, so the toggled region remains selected. */
let reselect_lines = (z: t, num_newlines: int): t => {
  let or_stay = OptUtil.replace;
  /* Move to start of current (last) line. Use raw variant so we land
   * at the literal line edge (not past leading indent), keeping the
   * subsequent Select.to_linebreak symmetric. */
  let z = or_stay(Move.to_linebreak_raw(Left), z);
  /* Cross linebreaks going left to reach start of first line */
  let z =
    List.fold_left(
      ~f=
        (z, _) =>
          z
          |> or_stay(Move.by_char(Left))
          |> or_stay(Move.to_linebreak_raw(Left)),
      ~init=z,
      List.init(num_newlines, ~f=Fn.id),
    );
  or_stay(
    Zipper.extend((step, z) => {
      /* Select to end of current (first) line */
      let z = or_stay(Select.by_linebreak(step, Right), z);
      /* Cross linebreaks going right, selecting each subsequent line */
      Some(
        List.fold_left(
          ~f=
            (z, _) =>
              z
              |> or_stay(Select.by(ByToken, step, Right))
              |> or_stay(Select.by_linebreak(step, Right)),
          ~init=z,
          List.init(num_newlines, ~f=Fn.id),
        ),
      );
    }),
    z,
  );
};

/* Like #2970, expand at whole pieces. A token that crosses a line
   break belongs to the selection in its entirety. */
let whole_rows = (z: t) => {
  let last_break =
    Option.exists(List.last(z.selection.content), ~f=Piece.is_linebreak);
  let z = {
    ...z,
    caret: Outer,
    selection: {
      ...z.selection,
      anchor_caret: Outer,
      smart_rounded: false,
    },
  };
  let extend = (d, z) =>
    OptUtil.replace(
      do_until_text_linebreak(Select.local(ByToken), d),
      Zipper.focus_on(d, z),
    );
  let z = extend(Left, z);
  let z = Zipper.focus_on(Right, z);
  last_break
    ? OptUtil.replace(Select.local(ByToken, Left), z) : extend(Right, z);
};

let without_marker = line => {
  let rest = String.lstrip(line, ~drop=c => c == ' ' || c == '\t');
  let spaces =
    String.prefix(line, String.length(line) - String.length(rest));
  String.is_prefix(rest, ~prefix="#") && !Token.is_block(rest)
    ? Some(
        spaces
        ++ String.drop_prefix(
             rest,
             String.is_prefix(rest, ~prefix="# ") ? 2 : 1,
           ),
      )
    : None;
};

let toggle = text => {
  let lines = String.split(text, ~on='\n');
  let lines =
    switch (Option.all(List.map(lines, ~f=without_marker))) {
    | Some(code) => code
    | None => List.map(lines, ~f=s => "# " ++ s)
    };
  (String.concat(~sep="\n", lines), List.length(lines) - 1);
};

let go = (z: t, ~root) => {
  open OptUtil.Syntax;
  let selected = whole_rows(z);
  let (refractors, cut) =
    Zipper.take_manuals(selected.selection.content, selected);
  let (text, _) =
    Printer.selected_text(~holes="", ~concave_holes="", ~refractors, cut);
  let (text, breaks) = toggle(text);
  let start = Zipper.destroy_selection(cut) |> Caret.set(Outer);
  let+ z = Parser.to_zipper(~root, ~was=selected, ~zipper_init=start, text);
  let z = Settle.go(~was=selected, ~root, z);
  reselect_lines(z, breaks);
};
