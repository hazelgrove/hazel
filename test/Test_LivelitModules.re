open Alcotest;
open Language;
open Haz3lcore;
open Test_Evaluator_Prelude;

/* Livelits written as modules against one signature, with the module system
   alone: the definitions of hazel-programs/docs/livelits (on the livelits
   branch), before a program can define a `^name`. HTML is a type of the program
   here, and a use `^slider(m)` is written `Slider.expand(m)`. */

type outcome =
  /* No errors, and it evaluates to this. */
  | Value(string)
  /* The errors: the start of the text each is at, and its message. */
  | Errors(list((string, string)));

let html = {|
type Html(a) =
  + Text(String)
  + Range(Int, Int, Int, Int -> a)
  + Check(Bool, Bool -> a)
  + Field(String, String -> a)
  + Button(String, a)
  + Row([Html(a)])
in |};

let members = {|
  let init : Model;
  let update : Model -> Action -> Model;
  let view : Model -> Html(Action);
  let expand : Model -> Expansion
} in |};

/* One signature that hides all three types; one that is told what a use means;
   and one that is told what a use's text holds too. */
let signatures =
  html
  ++ "type Livelit = { type Model; type Action; type Expansion;"
  ++ members
  ++ "type LivelitAt(e) = { type Model; type Action; type Expansion = e;"
  ++ members
  ++ "type LivelitOf(m, e) = { type Model = m; type Action; type Expansion = e;"
  ++ members;

let slider = {|{
  type Model = Int;
  type Action = Int;
  type Expansion = Int;
  let init = 50;
  let update = fun _ -> fun a -> a;
  let view = fun m -> Row([Range(0, 100, m, fun n -> n), Text(string_of_int(m))]);
  let expand = fun m -> m
}|};

let checkbox = {|{
  type Model = Bool;
  type Action = + Toggle;
  type Expansion = Bool;
  let init = false;
  let update = fun m -> fun a -> case a | Toggle => !m end;
  let view = fun m -> Check(m, fun _ -> Toggle);
  let expand = fun m -> m
}|};

let mode = {|{
  type Model = + On + Off;
  type Action = + Toggle;
  type Expansion = Bool;
  let init = Off;
  let update = fun m -> fun Toggle -> case m | On => Off | Off => On end;
  let view = fun m -> Check(case m | On => true | Off => false end, fun _ -> Toggle);
  let expand : Model -> Bool = fun m -> case m | On => true | Off => false end
}|};

/* With a helper that the signature does not have. */
let color = {|{
  type Model = (Int, Int, Int);
  type Action = + SetHue(Int) + Pick(Int, Int);
  type Expansion = String;
  let css = fun (h, w, b) : Model ->
    "hwb(" ++ string_of_int(h) ++ " " ++ string_of_int(w) ++ "% " ++ string_of_int(b) ++ "%)";
  let init = (160, 25, 10);
  let update = fun (h, w, b) -> fun a ->
    case a | SetHue(n) => (n, w, b) | Pick(x, y) => (h, x, y) end;
  let view = fun (h, w, b) ->
    Row([Range(0, 359, h, fun n -> SetHue(n)), Button("white", Pick(100, 0)), Text(css((h, w, b)))]);
  let expand = fun m -> css(m)
}|};

let text = {|{
  type Model = (text = String, shout = Bool);
  type Action = + Typed(String) + Shout(Bool);
  type Expansion = String;
  let init = (text = "", shout = false);
  let update = fun m -> fun a ->
    case a
    | Typed(s) => (text = s, shout = m.shout)
    | Shout(b) => (text = m.text, shout = b)
    end;
  let view = fun m -> Row([Field(m.text, fun s -> Typed(s)), Check(m.shout, fun b -> Shout(b))]);
  let expand = fun m -> if m.shout then m.text ++ "!" else m.text
}|};

let livelit = (name, signature, definition, rest) =>
  signatures
  ++ "module "
  ++ name
  ++ " : "
  ++ signature
  ++ " = "
  ++ definition
  ++ " in "
  ++ rest;

/* [definition] with its member [from] replaced. */
let but = (definition, from, into) =>
  if (String.is_substring(definition, ~substring=from)) {
    String.substr_replace_first(definition, ~pattern=from, ~with_=into);
  } else {
    failwith("The definition has no " ++ from);
  };

/* The paper's commands and splices (Fig. 3), as types of the program. */
let commands =
  {|
type Ref = + Ref(Int) in
type Code = + IntLit(Int) + Name(String) + Lam(String, Code) + Tup([Code]) in
type UpdateCmd(a) =
  + Pure(a)
  + NewSplice(Code, Ref -> UpdateCmd(a))
  + SetSplice(Ref, Code, () -> UpdateCmd(a))
in
type ViewCmd(a) =
  + Done(a)
  + EvalSplice(Ref, Option(Int) -> ViewCmd(a))
in |}
  ++ html
  ++ {|type MacroLivelit(e) = {
  type Model;
  type Action;
  type Expansion = e;
  let init : UpdateCmd(Model);
  let update : Model -> Action -> UpdateCmd(Model);
  let view : Model -> ViewCmd(Html(Action));
  let expand : Model -> (Code, [Ref])
} in
|};

let two_splices = {|{
  type Model = (Ref, Ref);
  type Action = + ClickOn(Int, Int);
  type Expansion = (Int, Int);
  let init = NewSplice(IntLit(0), fun r -> NewSplice(IntLit(100), fun a -> Pure((r, a))));
  let update = fun (r, a) -> fun ClickOn(x, y) ->
    SetSplice(r, IntLit(x), fun () -> SetSplice(a, IntLit(y), fun () -> Pure((r, a))));
  let view = fun (r, a) ->
    EvalSplice(r, fun v -> Done(
      case v | Some(n) => Button(string_of_int(n), ClickOn(n, 1)) | None => Text("X") end));
  let expand = fun (r, a) -> (Lam("r", Lam("a", Tup([Name("r"), Name("a")]))), [r, a])
}|};

/* What the editor would do: perform an UpdateCmd, numbering its splices. */
let perform = {|
let perform : poly a -> (UpdateCmd(a), Int) -> (a, Int) =
  typfun a -> fun (c, n) ->
    case c
    | Pure(x) => (x, n)
    | NewSplice(_, k) => perform@<a>(k(Ref(n)), n + 1)
    | SetSplice(_, _, k) => perform@<a>(k(()), n)
    end
in |};

let programs: list((string, string, outcome)) = [
  (
    "slider: against the signature that hides all",
    livelit("Slider", "Livelit", slider, {|Slider.expand(Slider.init)|}),
    Value("50"),
  ),
  (
    "slider: against the signature told its expansion",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      slider,
      {|Slider.expand(Slider.init)|},
    ),
    Value("50"),
  ),
  (
    "checkbox: against the signature that hides all",
    livelit(
      "Checkbox",
      "Livelit",
      checkbox,
      {|Checkbox.expand(Checkbox.init)|},
    ),
    Value("false"),
  ),
  (
    "checkbox: against the signature told its expansion",
    livelit(
      "Checkbox",
      "LivelitAt(Bool)",
      checkbox,
      {|Checkbox.expand(Checkbox.init)|},
    ),
    Value("false"),
  ),
  (
    "color: against the signature that hides all",
    livelit("Color", "Livelit", color, {|Color.expand(Color.init)|}),
    Value("\"hwb(160 25% 10%)\""),
  ),
  (
    "color: against the signature told its expansion",
    livelit(
      "Color",
      "LivelitAt(String)",
      color,
      {|Color.expand(Color.init)|},
    ),
    Value("\"hwb(160 25% 10%)\""),
  ),
  (
    "text: against the signature that hides all",
    livelit("Field", "Livelit", text, {|Field.expand(Field.init)|}),
    Value("\"\""),
  ),
  (
    "text: against the signature told its expansion",
    livelit("Field", "LivelitAt(String)", text, {|Field.expand(Field.init)|}),
    Value("\"\""),
  ),
  (
    "slider: a drag, through view, update and expand",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      slider,
      {|case Slider.view(Slider.init) | Row(Range(_, _, _, f) :: _) => Slider.expand(Slider.update(Slider.init)(f(7))) + 1 | _ => 0 end|},
    ),
    Value("8"),
  ),
  (
    "checkbox: a click",
    livelit(
      "Checkbox",
      "LivelitAt(Bool)",
      checkbox,
      {|case Checkbox.view(Checkbox.init) | Check(_, f) => !Checkbox.expand(Checkbox.update(Checkbox.init)(f(true))) | _ => true end|},
    ),
    Value("false"),
  ),
  (
    "color: a drag and a click",
    livelit(
      "Color",
      "LivelitAt(String)",
      color,
      {|case Color.view(Color.init) | Row([Range(_, _, _, f), Button(_, a), _]) => Color.expand(Color.update(Color.update(Color.init)(f(5)))(a)) ++ ";" | _ => "" end|},
    ),
    Value("\"hwb(5 100% 0%);\""),
  ),
  (
    "text: typing and a click",
    livelit(
      "Field",
      "LivelitAt(String)",
      text,
      {|case Field.view(Field.init) | Row([Field(_, f), Check(_, g)]) => Field.expand(Field.update(Field.update(Field.init)(f("hi")))(g(true))) | _ => "" end|},
    ),
    Value("\"hi!\""),
  ),
  (
    "hidden: the model is not an Int outside",
    livelit("Slider", "LivelitAt(Int)", slider, {|Slider.init + 1|}),
    Errors([
      (
        "Slider.init",
        "Expecting type Int but got inconsistent type Slider.Model",
      ),
    ]),
  ),
  (
    "hidden: a model is not an action",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      slider,
      {|Slider.update(Slider.init)(Slider.init)|},
    ),
    Errors([
      (
        "Slider.init",
        "Expecting type Slider.Action but got inconsistent type Slider.Model",
      ),
    ]),
  ),
  (
    "hidden: an action's constructor has no name outside",
    livelit(
      "Checkbox",
      "LivelitAt(Bool)",
      checkbox,
      {|Checkbox.update(Checkbox.init)(Toggle)|},
    ),
    Errors([("Toggle", "Constructor is not defined")]),
  ),
  (
    "hidden: a helper is not a member",
    livelit("Color", "LivelitAt(String)", color, {|Color.css|}),
    Errors([
      (
        "`css`",
        "Module has no member css; its members are init, update, view, expand",
      ),
    ]),
  ),
  (
    "hidden: one livelit's model is not another's",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      slider,
      {|module Other : LivelitAt(Int) = Slider in Slider.expand(Other.init)|},
    ),
    Errors([
      (
        "Other.init",
        "Expecting type Slider.Model but got inconsistent type Other.Model",
      ),
    ]),
  ),
  (
    "expansion: hidden by the plain signature, a use is no Int",
    livelit("Slider", "Livelit", slider, {|Slider.expand(Slider.init) + 1|}),
    Errors([
      (
        "Slider.expand(Slider.init)",
        "Expecting type Int but got inconsistent type Slider.Expansion",
      ),
    ]),
  ),
  (
    "expansion: told, a use is an Int",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      slider,
      {|Slider.expand(Slider.init) + 1|},
    ),
    Value("51"),
  ),
  (
    "expansion: told, a use is no String",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      slider,
      {|Slider.expand(Slider.init) ++ ""|},
    ),
    Errors([
      (
        "Slider.expand(Slider.init)",
        "Expecting type String but got inconsistent type Slider.Expansion",
      ),
    ]),
  ),
  (
    "use: a model written in the program, told its type",
    livelit(
      "Slider",
      "LivelitOf(Int, Int)",
      slider,
      {|Slider.expand(25) + Slider.expand(75)|},
    ),
    Value("100"),
  ),
  (
    "use: a model of the wrong type, told its type",
    livelit("Slider", "LivelitOf(Int, Int)", slider, {|Slider.expand(true)|}),
    Errors([
      ("true", "Expecting type Slider.Model but got inconsistent type Bool"),
    ]),
  ),
  (
    "use: a labeled model, told its type",
    livelit(
      "Field",
      "LivelitOf((text = String, shout = Bool), String)",
      text,
      {|Field.expand((text = "hi", shout = true))|},
    ),
    Value("\"hi!\""),
  ),
  (
    "wrong: expand's body",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      but(slider, {|let expand = fun m -> m|}, {|let expand = fun m -> "x"|}),
      {|Slider.expand(Slider.init)|},
    ),
    Errors([
      ("\"x\"", "Expecting type Int but got inconsistent type String"),
    ]),
  ),
  (
    "wrong: expand's body, all hidden",
    livelit(
      "Slider",
      "Livelit",
      but(slider, {|let expand = fun m -> m|}, {|let expand = fun m -> "x"|}),
      {|Slider.expand(Slider.init)|},
    ),
    Errors([
      ("\"x\"", "Expecting type Expansion but got inconsistent type String"),
    ]),
  ),
  (
    "wrong: Expansion is not the type told",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      but(slider, {|type Expansion = Int|}, {|type Expansion = Bool|}),
      {|Slider.expand(Slider.init)|},
    ),
    Errors([
      (
        "Bool",
        "Type member Expansion is defined as Bool but its signature declares Int",
      ),
    ]),
  ),
  (
    "wrong: expand is no function",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      but(slider, {|let expand = fun m -> m|}, {|let expand = 5|}),
      {|Slider.expand(Slider.init)|},
    ),
    Errors([
      ("5", "Expecting type Model -> Int but got inconsistent type Int"),
    ]),
  ),
  (
    "wrong: init",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      but(slider, {|let init = 50|}, {|let init = true|}),
      {|Slider.expand(Slider.init)|},
    ),
    Errors([
      ("true", "Expecting type Model but got inconsistent type Bool"),
    ]),
  ),
  (
    "wrong: update's result",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      but(slider, {|fun _ -> fun a -> a|}, {|fun _ -> fun a -> true|}),
      {|Slider.expand(Slider.init)|},
    ),
    Errors([
      ("true", "Expecting type Model but got inconsistent type Bool"),
    ]),
  ),
  (
    "wrong: view emits no Action",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      but(slider, {|fun n -> n|}, {|fun n -> true|}),
      {|Slider.expand(Slider.init)|},
    ),
    Errors([
      ("true", "Expecting type Action but got inconsistent type Bool"),
    ]),
  ),
  (
    "wrong: view answers no Html",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      but(
        slider,
        {|Row([Range(0, 100, m, fun n -> n), Text(string_of_int(m))])|},
        {|m|},
      ),
      {|Slider.expand(Slider.init)|},
    ),
    Errors([
      ("m", "Expecting type Html(Action) but got inconsistent type Model"),
    ]),
  ),
  (
    "wrong: expand is missing",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      but(slider, {|;
  let expand = fun m -> m|}, {||}),
      {|Slider.expand(Slider.init)|},
    ),
    Errors([
      (
        "{ type Model = Int; type Actio",
        "Module is missing members required by its signature: expand",
      ),
    ]),
  ),
  (
    "wrong: update is missing",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      but(slider, {|  let update = fun _ -> fun a -> a;
|}, {||}),
      {|Slider.expand(Slider.init)|},
    ),
    Errors([
      (
        "{ type Model = Int; type Actio",
        "Module is missing members required by its signature: update",
      ),
    ]),
  ),
  (
    "wrong: Action is missing",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      but(slider, {|  type Action = Int;
|}, {||}),
      {|Slider.expand(Slider.init)|},
    ),
    Errors([
      (
        "{ type Model = Int; type Expan",
        "Module is missing members required by its signature: Action",
      ),
    ]),
  ),
  (
    "wrong: an action update does not handle",
    livelit(
      "Checkbox",
      "LivelitAt(Bool)",
      but(checkbox, {|+ Toggle;|}, {|+ Toggle + Clear;|}),
      {|Checkbox.expand(Checkbox.init)|},
    ),
    Errors([("case a | Toggle => ! m end", "Match is not exhaustive")]),
  ),
  (
    "wrong: no module",
    livelit("Slider", "LivelitAt(Int)", "5", {|1|}),
    Errors([
      ("5", "Expecting type LivelitAt(Int) but got inconsistent type Int"),
    ]),
  ),
  (
    "unfinished: expand is a hole",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      but(slider, {|let expand = fun m -> m|}, {|let expand = ?|}),
      {|Slider.expand(Slider.init)|},
    ),
    Errors([]),
  ),
  (
    "any livelit: a function of one",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      slider,
      {|let start = fun (l : LivelitAt(Int)) -> l.expand(l.init) in start(Slider) + 1|},
    ),
    Value("51"),
  ),
  (
    "any livelit: of any expansion",
    signatures
    ++ "module Slider : LivelitAt(Int) = "
    ++ slider
    ++ {| in let start : poly e -> LivelitAt(e) -> e = typfun e -> fun l -> l.expand(l.init) in start@<Int>(Slider) + 1|},
    Value("51"),
  ),
  (
    "any livelit: one that sees all of its members is not one",
    signatures
    ++ "module Slider = "
    ++ slider
    ++ {| in let start = fun (l : LivelitAt(Int)) -> l.expand(l.init) in start(Slider)|},
    Errors([
      (
        "Slider",
        "Expecting type LivelitAt(Int) but got inconsistent type { type Model = Int; type Action = Int; type Expansion = Int; let init:Int; let update:? -> ? -> ?; let view:? -> Html(?); let expand:? -> ? }",
      ),
    ]),
  ),
  (
    "any livelit: a list",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      slider,
      {|case [Slider, Slider] | l :: _ => l.expand(l.init) + 1 | [] => 0 end|},
    ),
    Value("51"),
  ),
  (
    "in a module: a library of livelits",
    signatures
    ++ "module Lib = { module Slider : LivelitAt(Int) = "
    ++ slider
    ++ {| } in Lib.Slider.expand(Lib.Slider.init) + 1|},
    Value("51"),
  ),
  (
    "in a module: hidden there too",
    signatures
    ++ "module Lib = { module Slider : LivelitAt(Int) = "
    ++ slider
    ++ {| } in Lib.Slider.init + 1|},
    Errors([
      (
        "Lib.Slider.init",
        "Expecting type Int but got inconsistent type Lib.Slider.Model",
      ),
    ]),
  ),
  (
    "parameters: bounds",
    signatures
    ++ "let slider : (Int, Int) -> LivelitAt(Int) = fun (lo, hi) -> "
    ++ but(
         but(slider, "let init = 50", "let init = (lo + hi) / 2"),
         "Range(0, 100",
         "Range(lo, hi",
       )
    ++ {| in module Die = slider(1, 6) in module Percent = slider(0, 100) in Die.expand(Die.init) + Percent.expand(Percent.init)|},
    Value("53"),
  ),
  (
    "parameters: two instances have two models",
    signatures
    ++ "let slider : (Int, Int) -> LivelitAt(Int) = fun (lo, hi) -> "
    ++ but(
         but(slider, "let init = 50", "let init = (lo + hi) / 2"),
         "Range(0, 100",
         "Range(lo, hi",
       )
    ++ {| in module Die = slider(1, 6) in module Percent = slider(0, 100) in Die.expand(Percent.init)|},
    Errors([
      (
        "Percent.init",
        "Expecting type Die.Model but got inconsistent type Percent.Model",
      ),
    ]),
  ),
  (
    "parameters: two instances, annotated, have two models",
    signatures
    ++ "let slider : (Int, Int) -> LivelitAt(Int) = fun (lo, hi) -> "
    ++ but(
         but(slider, "let init = 50", "let init = (lo + hi) / 2"),
         "Range(0, 100",
         "Range(lo, hi",
       )
    ++ {| in module Die : LivelitAt(Int) = slider(1, 6) in module Percent : LivelitAt(Int) = slider(0, 100) in Die.expand(Percent.init)|},
    Errors([
      (
        "Percent.init",
        "Expecting type Die.Model but got inconsistent type Percent.Model",
      ),
    ]),
  ),
  (
    "parameters: a type",
    signatures
    ++ {|let either : poly a -> (a, a) -> LivelitAt(a) = typfun a -> fun (yes, no) -> {
  type Model = Bool;
  type Action = Bool;
  type Expansion = a;
  let init = true;
  let update = fun _ -> fun b -> b;
  let view = fun m -> Check(m, fun b -> b);
  let expand = fun m -> if m then yes else no
} in module E : LivelitAt(String) = either@<String>("y", "n") in E.expand(E.init) ++ "!"|},
    Value("\"y!\""),
  ),
  (
    "parameters: a type, and a wrong use",
    signatures
    ++ {|let either : poly a -> (a, a) -> LivelitAt(a) = typfun a -> fun (yes, no) -> {
  type Model = Bool;
  type Action = Bool;
  type Expansion = a;
  let init = true;
  let update = fun _ -> fun b -> b;
  let view = fun m -> Check(m, fun b -> b);
  let expand = fun m -> if m then yes else no
} in module E : LivelitAt(String) = either@<String>("y", "n") in E.expand(E.init) + 1|},
    Errors([
      (
        "E.expand(E.init)",
        "Expecting type Int but got inconsistent type E.Expansion",
      ),
    ]),
  ),
  (
    "a recursive model",
    livelit(
      "Tree",
      "LivelitAt([Int])",
      {|{
  type Model = + Leaf + Node(Model, Int, Model);
  type Action = + Insert(Int);
  type Expansion = [Int];
  let init = Leaf;
  let add : (Model, Int) -> Model = fun (t, n) ->
    case t
    | Leaf => Node(Leaf, n, Leaf)
    | Node(l, k, r) => if n < k then Node(add((l, n)), k, r) else Node(l, k, add((r, n)))
    end;
  let update = fun t -> fun Insert(n) -> add((t, n));
  let view = fun t -> Button("add", Insert(1));
  let expand : Model -> [Int] = fun t ->
    case t | Leaf => [] | Node(l, k, r) => expand(l) @ [k] @ expand(r) end
}|},
      {|case Tree.view(Tree.init) | Button(_, a) => Tree.expand(Tree.update(Tree.update(Tree.init)(a))(a)) | _ => [] end|},
    ),
    Value("[1, 1]"),
  ),
  (
    "splices: Fig. 3 with two, made and overwritten",
    commands
    ++ perform
    ++ "module Two : MacroLivelit((Int, Int)) = "
    ++ two_splices
    ++ {| in let (m, n) = perform@<Two.Model>(Two.init, 0) in case Two.view(m) | EvalSplice(_, k) => (case k(Some(3)) | Done(Button(_, a)) => (let (m, n) = perform@<Two.Model>(Two.update(m)(a), n) in case Two.expand(m) | (_, [Ref(r), Ref(a)]) => (n, r, a) | _ => (0, 0, 0) end) | _ => (0, 0, 0) end) | _ => (0, 0, 0) end|},
    Value("(2, 0, 1)"),
  ),
  (
    "splices: eval_splice in update",
    commands
    ++ "module Two : MacroLivelit((Int, Int)) = "
    ++ but(
         two_splices,
         "SetSplice(r, IntLit(x), fun () ->",
         "EvalSplice(r, fun _ ->",
       )
    ++ " in 1",
    Errors([
      (
        "EvalSplice(r, (fun _ -> SetSpl",
        "Expecting type UpdateCmd(Model) but got inconsistent type ViewCmd(?)",
      ),
      (
        "SetSplice(a, IntLit(y), (fun (",
        "Expecting type ViewCmd(?) but got inconsistent type UpdateCmd(?)",
      ),
    ]),
  ),
  (
    "expand as a sum of two ways",
    html
    ++ {|type L2(e) = { type Model; type Expansion = e; let init : Model; let expand : + Functional(Model -> Expansion) + Macro(Model -> String) } in module S : L2(Int) = { type Model = Int; type Expansion = Int; let init = 50; let expand = Functional(fun m -> m) } in case S.expand | Functional(f) => f(S.init) + 1 | Macro(_) => 0 end|},
    Value("51"),
  ),
  (
    "use: a model with the definition's own constructors, no signature",
    signatures ++ "module Checkbox = " ++ mode ++ " in Checkbox.expand(On)",
    Value("true"),
  ),
  (
    "use: a model with constructors from outside, told its type",
    "type Mode = + On + Off in "
    ++ livelit(
         "Checkbox",
         "LivelitOf(Mode, Bool)",
         but(mode, "type Model = + On + Off", "type Model = Mode"),
         {|Checkbox.expand(On)|},
       ),
    Value("true"),
  ),
  (
    "expansion: a labeled tuple",
    "type Pair = (lo = Int, hi = Int) in "
    ++ livelit(
         "Slider",
         "LivelitAt(Pair)",
         but(
           but(slider, "type Expansion = Int", "type Expansion = Pair"),
           "let expand = fun m -> m",
           "let expand = fun m -> (m, m + 1)",
         ),
         {|Slider.expand(Slider.init).hi + 1|},
       ),
    Value("52"),
  ),
  (
    "expansion: a function",
    livelit(
      "Slider",
      "LivelitAt(Int -> Int)",
      but(
        but(slider, "type Expansion = Int", "type Expansion = Int -> Int"),
        "let expand = fun m -> m",
        "let expand = fun m -> fun n -> m + n",
      ),
      {|Slider.expand(Slider.init)(1)|},
    ),
    Value("51"),
  ),
  (
    "expansion: another module's hidden type",
    "module Id : { type T; let of : Int -> T; let to : T -> Int } = { type T = Int; let of = fun n -> n; let to = fun n -> n } in "
    ++ livelit(
         "Slider",
         "LivelitAt(Id.T)",
         but(
           but(slider, "type Expansion = Int", "type Expansion = Id.T"),
           "let expand = fun m -> m",
           "let expand = fun m -> Id.of(m)",
         ),
         {|Id.to(Slider.expand(Slider.init))|},
       ),
    Value("50"),
  ),
  (
    "wrong: two members at once",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      but(
        but(slider, "let init = 50", "let init = true"),
        "let expand = fun m -> m",
        {|let expand = fun m -> "x"|},
      ),
      {|Slider.expand(Slider.init)|},
    ),
    Errors([
      ("\"x\"", "Expecting type Int but got inconsistent type String"),
      ("true", "Expecting type Model but got inconsistent type Bool"),
    ]),
  ),
  (
    "wrong: expand's body, of unknown type",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      but(
        slider,
        {|let expand = fun m -> m|},
        {|let expand = fun m -> ("x" : ?)|},
      ),
      {|Slider.expand(Slider.init)|},
    ),
    Errors([]),
  ),
  (
    "a helper before the module",
    signatures
    ++ "module Slider : LivelitAt(Int) = let top = 7 in "
    ++ but(slider, {|let init = 50|}, {|let init = top|})
    ++ {| in Slider.expand(Slider.init) + 1|},
    Value("8"),
  ),
  (
    "a definition that names the client's variable",
    "let top = 7 in "
    ++ livelit(
         "Slider",
         "LivelitAt(Int)",
         but(slider, {|let init = 50|}, {|let init = top|}),
         {|Slider.expand(Slider.init) + 1|},
       ),
    Value("8"),
  ),
  (
    "function sugar in members",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      but(
        but(
          slider,
          "let update = fun _ -> fun a -> a",
          "let update(m)(a) = a",
        ),
        "let expand = fun m -> m",
        "let expand(m) = m",
      ),
      {|Slider.expand(Slider.init) + 1|},
    ),
    Value("51"),
  ),
  (
    "a livelit made of another",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      slider,
      {|let map : poly a, b -> (a -> b, Html(a)) -> Html(b) = typfun a, b -> fun (f, h) ->
  let all : [Html(a)] -> [Html(b)] = fun hs ->
    case hs | [] => [] | x :: rest => map@<a, b>(f, x) :: all(rest) end in
  case h
  | Text(s) => Text(s)
  | Range(lo, hi, n, g) => Range(lo, hi, n, fun x -> f(g(x)))
  | Check(c, g) => Check(c, fun x -> f(g(x)))
  | Field(s, g) => Field(s, fun x -> f(g(x)))
  | Button(s, x) => Button(s, f(x))
  | Row(hs) => Row(all(hs))
  end in module Signed : LivelitAt(Int) = {
  type Model = (Slider.Model, Bool);
  type Action = + Inner(Slider.Action) + Flip;
  type Expansion = Int;
  let init = (Slider.init, false);
  let update = fun (m, b) -> fun a ->
    case a | Inner(i) => (Slider.update(m)(i), b) | Flip => (m, !b) end;
  let view = fun (m, b) ->
    Row([map@<Slider.Action, Action>(fun i -> Inner(i), Slider.view(m)), Check(b, fun _ -> Flip)]);
  let expand = fun (m, b) -> if b then 0 - Slider.expand(m) else Slider.expand(m)
} in case Signed.view(Signed.init) | Row([Row(Range(_, _, _, f) :: _), Check(_, g)]) => Signed.expand(Signed.update(Signed.update(Signed.init)(f(7)))(g(true))) + 8 | _ => 0 end|},
    ),
    Value("1"),
  ),
  (
    "wrong: a part of init, all told",
    livelit(
      "Color",
      "LivelitOf((Int, Int, Int), String)",
      but(color, "(160,", "(true,"),
      "1",
    ),
    Errors([("true", "Expecting type Int but got inconsistent type Bool")]),
  ),
];

/* What does not do what a livelit needs, as it is today. */
let gaps: list((string, string, outcome)) = [
  /* A use keeps its model in the program's text, outside the module, so with a
     hidden Model none can be written: livelits have to check it where the
     definition is open. */
  (
    "use: a model written in the program, all hidden",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      slider,
      {|Slider.expand(25) + Slider.expand(75)|},
    ),
    Errors([
      ("25", "Expecting type Slider.Model but got inconsistent type Int"),
      ("75", "Expecting type Slider.Model but got inconsistent type Int"),
    ]),
  ),
  (
    "use: a model with the definition's own constructors, all hidden",
    livelit("Checkbox", "LivelitAt(Bool)", mode, {|Checkbox.expand(On)|}),
    Errors([("On", "Constructor is not defined")]),
  ),
  /* A part of a type the signature hides is called `?`, although the mistake is
     inside the module, which defines the type. */
  (
    "wrong: a part of init, the model hidden",
    livelit(
      "Color",
      "LivelitAt(String)",
      but(color, "(160,", "(true,"),
      "1",
    ),
    Errors([("true", "Expecting type ? but got inconsistent type Bool")]),
  ),
  (
    "a livelit made of another: the inner model stays hidden",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      slider,
      {|let map : poly a, b -> (a -> b, Html(a)) -> Html(b) = typfun a, b -> fun (f, h) ->
  let all : [Html(a)] -> [Html(b)] = fun hs ->
    case hs | [] => [] | x :: rest => map@<a, b>(f, x) :: all(rest) end in
  case h
  | Text(s) => Text(s)
  | Range(lo, hi, n, g) => Range(lo, hi, n, fun x -> f(g(x)))
  | Check(c, g) => Check(c, fun x -> f(g(x)))
  | Field(s, g) => Field(s, fun x -> f(g(x)))
  | Button(s, x) => Button(s, f(x))
  | Row(hs) => Row(all(hs))
  end in module Signed : LivelitAt(Int) = {
  type Model = (Slider.Model, Bool);
  type Action = + Inner(Slider.Action) + Flip;
  type Expansion = Int;
  let init = (50, false);
  let update = fun (m, b) -> fun a ->
    case a | Inner(i) => (Slider.update(m)(i), b) | Flip => (m, !b) end;
  let view = fun (m, b) ->
    Row([map@<Slider.Action, Action>(fun i -> Inner(i), Slider.view(m)), Check(b, fun _ -> Flip)]);
  let expand = fun (m, b) -> if b then 0 - Slider.expand(m) else Slider.expand(m)
} in 1|},
    ),
    Errors([("50", "Expecting type ? but got inconsistent type Int")]),
  ),
  /* Nothing says of code what type it has: that needs quotation. */
  (
    "splices: quoted code of the wrong type",
    commands
    ++ "module Two : MacroLivelit((Int, Int)) = "
    ++ but(two_splices, {|Tup([Name("r"), Name("a")])|}, {|Name("r")|})
    ++ " in 1",
    Errors([]),
  ),
  /* By design: a type hidden by a module without a name has no name. */
  (
    "any livelit: its hidden types are unknown in a result",
    livelit(
      "Slider",
      "LivelitAt(Int)",
      slider,
      {|let start = fun (l : LivelitAt(Int)) -> l.init in start(Slider) ++ ""|},
    ),
    Errors([]),
  ),
  /* No program can define a `^name`. */
  (
    "a caret name: bound by let",
    signatures ++ "let ^pct : LivelitAt(Int) = " ++ slider ++ " in 1",
    Errors([("^pct", "\"^pct\" isn't a valid token")]),
  ),
  (
    "a caret name: bound by module",
    signatures ++ "module ^pct : LivelitAt(Int) = " ++ slider ++ " in 1",
    Errors([("^pct", "\"^pct\" isn't a valid token")]),
  ),
  (
    "a caret name: used",
    signatures
    ++ "let ^pct : LivelitAt(Int) = "
    ++ slider
    ++ " in ^pct(25) + 1",
    Errors([
      ("^pct", "\"^pct\" isn't a valid token"),
      ("^pct", "Variable pct is not bound"),
    ]),
  ),
];

/* Typing in a program takes about a second. */
let read = (source: string): Exp.t =>
  FastParse.of_text(
    ~materialize=Triggers.invoked_projector,
    ~collect_refractors=true,
    ~root=Sort.Exp,
    source,
  )
  |> Option.map(~f=seg => MakeTerm.go(seg).term)
  |> Option.value_or_thunk(~default=() => parse_exp(source));

let errors_of = (map: Statics.Map.t): list((string, string)) =>
  Id.Map.fold(map, ~init=[], ~f=(~key as _, ~data as info, acc) =>
    switch (Info.marks_of(info)) {
    | [] => acc
    | marks => [
        (
          String.prefix(ErrorPrint.term_string_of(info), 30)
          |> String.map(~f=c => Char.is_whitespace(c) ? ' ' : c),
          ErrorPrint.string_of_marks(info, marks),
        ),
        ...acc,
      ]
    }
  )
  |> List.dedup_and_sort(~compare=Poly.compare);

let test = ((name, source, outcome)) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp = read(source);
      let (map, elab) =
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
      let errors = errors_of(map);
      switch (outcome) {
      | Value(value) =>
        check(list(pair(string, string)), "no errors", [], errors);
        check(dhexp_typ, "value", parse_exp(value), evaluate(elab));
      | Errors(expected) =>
        check(list(pair(string, string)), "errors", expected, errors)
      };
    },
  );

let tests = ("LivelitModules", List.map(programs @ gaps, ~f=test));
