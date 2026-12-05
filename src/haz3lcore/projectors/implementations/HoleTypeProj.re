open Virtual_dom.Vdom;
open Node;
open ProjectorBase;
open Language;
open Util;

module M: Projector = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type model =
    | Typ(int);

  [@deriving (show({with_path: false}), sexp, yojson)]
  type action =
    | MoveCursor(int);

  let init = (any: Any.t): option(model) => {
    switch (any) {
    | Typ({term: Unknown(_), _}) => Some(Typ(0))
    | Any(_) => Some(Typ(0))
    | _ => None
    };
  };

  let elaborate_syntax = false;
  let focusable = Focusable.non;
  let error = (_, _): option(ProjectorBase.error) => None;

  let update = (model, info, a: action) =>
    switch (a, model) {
    | (MoveCursor(offset), Typ(i)) =>
      switch (info.inference) {
      | Some(sol_count) =>
        let num_tys =
          switch (sol_count) {
          | Single(_) => 1
          | Many(inf) => List.length(Lazy.force(inf))
          };
        if (num_tys == 0) {
          Typ(0);
        } else {
          let next_typ_index = (i + offset) mod num_tys;
          Typ(next_typ_index <= 0 ? num_tys : next_typ_index);
        };
      | None => Typ(0)
      }
    };

  let placeholder = (_, info) => {
    let width =
      switch (ProjectorBase.inference_candidates(info.inference)) {
      | [] => 1
      | [ty] => Token.bounding_box(Typ.pretty_print(ty)).col
      | _ => 3
      };
    ProjectorCore.Shape.inline(width);
  };

  let view = ({info, parent, _}: View.args(model, action)) => {
    let candidates = ProjectorBase.inference_candidates(info.inference);
    View.{
      inline:
        div(
          ~attrs=[Attr.classes(["main"])],
          [
            InferredTypeControl.view(
              ~candidates, ~selected=None, ~applied=false, ~on_select=index =>
              parent(ChooseInferredType(index))
            ),
          ],
        ),
      offside: None,
      overlay: None,
      below: None,
      error: false,
    };
  };
};
