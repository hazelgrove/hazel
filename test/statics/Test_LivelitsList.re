open Language;

/* The livelits of #3443 (hazel-programs/docs/livelits) as plain modules, for
   the list of what does not fit between them and our modules.

   `let ^name = { ... }` is `let name : S = { ... }`, where S is the `Livelit`
   signature with the definition's own Model, Action and Expansion in it, as
   UserLivelit.livelit_ana_ty of #3443 makes it. The types and modules that
   #3443 has as builtins are declared by [prelude]. A command is only its answer,
   `Pure(x)`, and `do x <- c in e` is `let Pure(x) = c in e`; `quote e end` is
   `quote_(e)`. So this says what checks, not what a livelit does. A use is its
   `expand`, or for a Macro, whose splices only the livelits can read, a hole of
   type Expansion. */

/* #3443's to_fixed and atan2 are builtins that dev lacks. */
let prelude =
  {hz|type SpliceRef = + SpliceRef(String, ?) in
type Exp = + IntLit(Int) + FloatLit(Float) + StringLit(String) + BoolLit(Bool) + Ident(String) + Lambda(String, Exp) + Abs(Exp -> Exp) + Quoted(?) in
type Typ = + IntT + FloatT + BoolT + StringT + AnyT in
type Dim = + FixedWidth(Int) in
type Result = + Val(?) + Indet in
type LivelitShape = + Inline(Int) + Block(Int, Int) + Tab(Int, Int) in
module Attr = {
  type KeyEvent = (key=String, code=String, ctrl=Bool, shift=Bool, alt=Bool, meta=Bool);
  type MouseEvent = (x=Float, y=Float, button=Int, ctrl=Bool, shift=Bool, alt=Bool, meta=Bool, occurred=Float, handled=Float);
  type T = + Id(String) + Class(String) + Classes([String]) + Disabled(Bool) + Placeholder(String) + Value(String) + Checked(Bool) + Selected(Bool) + ReadOnly(Bool) + Required(Bool) + AutoFocus(Bool) + Href(String) + Src(String) + Alt(String) + Title(String) + Target(String) + Type(String) + Name(String) + Min(String) + Max(String) + Step(String) + MaxLength(Int) + Pattern(String) + Width(String) + Height(String) + ColSpan(Int) + RowSpan(Int) + Style([(String, String)]) + Data(String, String) + OnClick(?) + OnDoubleClick(?) + OnMouseEnter(?) + OnMouseLeave(?) + OnFocus(?) + OnBlur(?) + OnSubmit(?) + OnMouseDown(MouseEvent -> ?) + OnMouseUp(MouseEvent -> ?) + OnMouseMove(MouseEvent -> ?) + OnClickAt((Int, Int) -> ?) + OnMouseDownAt((Int, Int) -> ?) + OnMouseMoveAt((Int, Int) -> ?) + OnMouseUpAt((Int, Int) -> ?) + OnWheelAt((Int, Int, Float, Float) -> ?) + OnKeyDown(KeyEvent -> ?) + OnKeyUp(KeyEvent -> ?) + OnKeyPress(KeyEvent -> ?) + OnInput(String -> ?) + OnChange(String -> ?) + Create(String, String) + BoolAttr(String, Bool);
  let id : (String) -> T = Id;
  let class : (String) -> T = Class;
  let classes : ([String]) -> T = Classes;
  let disabled : (Bool) -> T = Disabled;
  let placeholder : (String) -> T = Placeholder;
  let value : (String) -> T = Value;
  let checked : (Bool) -> T = Checked;
  let selected : (Bool) -> T = Selected;
  let read_only : (Bool) -> T = ReadOnly;
  let required : (Bool) -> T = Required;
  let auto_focus : (Bool) -> T = AutoFocus;
  let href : (String) -> T = Href;
  let src : (String) -> T = Src;
  let alt : (String) -> T = Alt;
  let title : (String) -> T = Title;
  let target : (String) -> T = Target;
  let type_ : (String) -> T = Type;
  let name : (String) -> T = Name;
  let min : (String) -> T = Min;
  let max : (String) -> T = Max;
  let step : (String) -> T = Step;
  let max_length : (Int) -> T = MaxLength;
  let pattern : (String) -> T = Pattern;
  let width : (String) -> T = Width;
  let height : (String) -> T = Height;
  let col_span : (Int) -> T = ColSpan;
  let row_span : (Int) -> T = RowSpan;
  let style : ([(String, String)]) -> T = Style;
  let data : ((String, String)) -> T = Data;
  let on_click : (?) -> T = OnClick;
  let on_double_click : (?) -> T = OnDoubleClick;
  let on_mouse_enter : (?) -> T = OnMouseEnter;
  let on_mouse_leave : (?) -> T = OnMouseLeave;
  let on_focus : (?) -> T = OnFocus;
  let on_blur : (?) -> T = OnBlur;
  let on_submit : (?) -> T = OnSubmit;
  let on_mouse_down : (MouseEvent -> ?) -> T = OnMouseDown;
  let on_mouse_up : (MouseEvent -> ?) -> T = OnMouseUp;
  let on_mouse_move : (MouseEvent -> ?) -> T = OnMouseMove;
  let on_click_at : ((Int, Int) -> ?) -> T = OnClickAt;
  let on_mouse_down_at : ((Int, Int) -> ?) -> T = OnMouseDownAt;
  let on_mouse_move_at : ((Int, Int) -> ?) -> T = OnMouseMoveAt;
  let on_mouse_up_at : ((Int, Int) -> ?) -> T = OnMouseUpAt;
  let on_wheel_at : ((Int, Int, Float, Float) -> ?) -> T = OnWheelAt;
  let on_key_down : (KeyEvent -> ?) -> T = OnKeyDown;
  let on_key_up : (KeyEvent -> ?) -> T = OnKeyUp;
  let on_key_press : (KeyEvent -> ?) -> T = OnKeyPress;
  let on_input : (String -> ?) -> T = OnInput;
  let on_change : (String -> ?) -> T = OnChange;
  let create : ((String, String)) -> T = Create;
  let bool_attr : ((String, Bool)) -> T = BoolAttr
} in
module Html = {
  type T = + Text(String) + Bool_(Bool) + Int_(Int) + Float_(Float) + Div([Attr.T], [T]) + Span([Attr.T], [T]) + P([Attr.T], [T]) + Pre([Attr.T], [T]) + Code([Attr.T], [T]) + Blockquote([Attr.T], [T]) + H1([Attr.T], [T]) + H2([Attr.T], [T]) + H3([Attr.T], [T]) + H4([Attr.T], [T]) + H5([Attr.T], [T]) + H6([Attr.T], [T]) + Ul([Attr.T], [T]) + Ol([Attr.T], [T]) + Li([Attr.T], [T]) + Form([Attr.T], [T]) + Label([Attr.T], [T]) + Input([Attr.T]) + TextArea([Attr.T], String) + Button([Attr.T], [T]) + Select([Attr.T], [T]) + Option([Attr.T], String) + A([Attr.T], [T]) + Img([Attr.T]) + Table([Attr.T], [T]) + Thead([Attr.T], [T]) + Tbody([Attr.T], [T]) + Tr([Attr.T], [T]) + Th([Attr.T], [T]) + Td([Attr.T], [T]) + Header([Attr.T], [T]) + Footer([Attr.T], [T]) + Nav([Attr.T], [T]) + Main([Attr.T], [T]) + Section([Attr.T], [T]) + Article([Attr.T], [T]) + Aside([Attr.T], [T]) + Br + Hr([Attr.T]) + Splice(SpliceRef) + SpliceResult(SpliceRef) + Node(String, [Attr.T], [T]);
  let text : (String) -> T = Text;
  let bool : (Bool) -> T = Bool_;
  let int : (Int) -> T = Int_;
  let float : (Float) -> T = Float_;
  let div : (([Attr.T], [T])) -> T = Div;
  let span : (([Attr.T], [T])) -> T = Span;
  let p : (([Attr.T], [T])) -> T = P;
  let pre : (([Attr.T], [T])) -> T = Pre;
  let code : (([Attr.T], [T])) -> T = Code;
  let blockquote : (([Attr.T], [T])) -> T = Blockquote;
  let h1 : (([Attr.T], [T])) -> T = H1;
  let h2 : (([Attr.T], [T])) -> T = H2;
  let h3 : (([Attr.T], [T])) -> T = H3;
  let h4 : (([Attr.T], [T])) -> T = H4;
  let h5 : (([Attr.T], [T])) -> T = H5;
  let h6 : (([Attr.T], [T])) -> T = H6;
  let ul : (([Attr.T], [T])) -> T = Ul;
  let ol : (([Attr.T], [T])) -> T = Ol;
  let li : (([Attr.T], [T])) -> T = Li;
  let form : (([Attr.T], [T])) -> T = Form;
  let label : (([Attr.T], [T])) -> T = Label;
  let input : ([Attr.T]) -> T = Input;
  let text_area : (([Attr.T], String)) -> T = TextArea;
  let button : (([Attr.T], [T])) -> T = Button;
  let select : (([Attr.T], [T])) -> T = Select;
  let option : (([Attr.T], String)) -> T = Option;
  let a : (([Attr.T], [T])) -> T = A;
  let img : ([Attr.T]) -> T = Img;
  let table : (([Attr.T], [T])) -> T = Table;
  let thead : (([Attr.T], [T])) -> T = Thead;
  let tbody : (([Attr.T], [T])) -> T = Tbody;
  let tr : (([Attr.T], [T])) -> T = Tr;
  let th : (([Attr.T], [T])) -> T = Th;
  let td : (([Attr.T], [T])) -> T = Td;
  let header : (([Attr.T], [T])) -> T = Header;
  let footer : (([Attr.T], [T])) -> T = Footer;
  let nav : (([Attr.T], [T])) -> T = Nav;
  let main : (([Attr.T], [T])) -> T = Main;
  let section : (([Attr.T], [T])) -> T = Section;
  let article : (([Attr.T], [T])) -> T = Article;
  let aside : (([Attr.T], [T])) -> T = Aside;
  let br : T = Br;
  let hr : ([Attr.T]) -> T = Hr;
  let splice : (SpliceRef) -> T = Splice;
  let splice_result : (SpliceRef) -> T = SpliceResult;
  let node : ((String, [Attr.T], [T])) -> T = Node
} in
type UpdateCmd(a) = + Pure(a) in
type ViewCmd(a) = + Pure(a) in
let new_splice : (Typ, Option(Exp)) -> UpdateCmd(SpliceRef) = fun _ -> Pure(SpliceRef("", ?)) in
let set_splice : (SpliceRef, Exp) -> UpdateCmd(()) = fun _ -> Pure(()) in
let eval_splice : SpliceRef -> ViewCmd(Option(Result)) = fun _ -> Pure(None) in
let editor : (SpliceRef, Dim) -> ViewCmd(Html.T) = fun _ -> Pure(Html.text("")) in
let result_view : (SpliceRef, Dim) -> ViewCmd(Option(Html.T)) = fun _ -> Pure(None) in
let view_return : poly a -> a -> ViewCmd(a) = typfun a -> fun x -> Pure(x) in
let quote_ : ? -> Exp = fun e -> Quoted(e) in
let unquote_ : Exp -> ? = fun _ -> ? in|hz}
  ++ {hz|
let to_fixed : (Float, Int) -> String = fun (x, _) -> string_of_float(x) in
let atan2 : (Float, Float) -> Float = fun (y, x) -> atan(y /. x) in
|hz};

let on_one_line = (text: string): string =>
  String.split_on_chars(text, ~on=[' ', '\n'])
  |> List.filter(~f=word => !String.is_empty(word))
  |> String.concat(~sep=" ");

let read = (program: string): Exp.t =>
  MenhirParser.Interface.parse_program(program)
  |> MenhirParser.Conversion.Exp.of_menhir_ast
  |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh());

/* Each error once: the term, and what is said of it. */
let errors_of = (exp: Exp.t): list(string) =>
  Haz3lcore.ErrorPrint.all(Test_Statics_Prelude.statics(exp))
  |> List.map(~f=error =>
       error
       |> String.chop_prefix_if_exists(~prefix="Error in term:")
       |> String.substr_replace_first(
            ~pattern="\nNature of error: ",
            ~with_=": ",
          )
       |> on_one_line
       |> String.substr_replace_first(~pattern=" : ", ~with_=": ")
     )
  |> List.dedup_and_sort(~compare=String.compare);

/* Slow, as each reads the 120 members of Html and Attr again (1.5 s). */
let gives = (name, program, errors) =>
  Alcotest.test_case(name, `Slow, () =>
    Alcotest.(check(list(string)))(
      name,
      List.sort(errors, ~compare=String.compare),
      errors_of(read(program)),
    )
  );

/* What a signature lists of a definition's helpers stands between << and >>. */
let marked = Str.regexp("<<\\([^>]*\\|[^>]>\\)*>>");
let without_helpers = Str.global_replace(marked, "");
let with_helpers = program =>
  program
  |> String.substr_replace_all(~pattern="<<", ~with_="")
  |> String.substr_replace_all(~pattern=">>", ~with_="");

let extra = name =>
  name ++ ": Module has members its signature does not declare: " ++ name;

/* A slide with S as #3443 fills it, where each helper is an error, and with the
   helpers listed in S, `let css`, where only what is [wrong] is. */
let slide = (~wrong=[], ~helpers, name, program) => [
  gives(
    name ++ ", as filled",
    prelude ++ without_helpers(program),
    wrong @ List.map(helpers, ~f=extra),
  ),
  gives(name ++ ", helpers listed", prelude ++ with_helpers(program), wrong),
];

let command = "type UpdateCmd(a) = + Pure(a) in\n";
/* The signature as a type with parameters. The hole item lets a definition have
   helpers. */
let livelit =
  command
  ++ "type Livelit(m, a, e) = { type Model = m; type Action = a; type Expansion = e; let init : UpdateCmd(m); let expand : m -> e; ? } in\n";
let slider = (~init="Pure(1)", ~expand="let expand = fun m -> twice(m)", ()) =>
  livelit
  ++ "let slider : Livelit(Int, Int, Int) = { type Model = Int; type Action = Int; type Expansion = Int; let twice = fun x : Int -> x * 2; let init = "
  ++ init
  ++ "; "
  ++ expand
  ++ " } in\n";

/* The smallest program for each point of the list. The text parser has no hole
   item in a signature, nor `}}}`, so these go through the editor's parser. */
let small =
  [
    (
      "a helper",
      "let a : { let x : Int } = { let h = 1; let x = h } in a.x",
      [extra("h")],
    ),
    (
      "a helper listed",
      "let a : { let h; let x : Int } = { let h = 1; let x = h } in a.x",
      [],
    ),
    (
      "a helper under a hole item",
      "let a : { let x : Int; ? } = { let h = 1; let x = h } in a.x",
      [],
    ),
    ("Livelit(m, a, e)", slider() ++ "slider.expand(3) + 1", []),
    (
      "Livelit(m, a, e), init wrong",
      slider(~init="Pure(true)", ()) ++ "1",
      ["true: Expecting type Int but got inconsistent type Bool"],
    ),
    (
      "Livelit(m, a, e), expand wrong",
      slider(~expand="let expand = fun m -> true", ()) ++ "1",
      ["true: Expecting type Int but got inconsistent type Bool"],
    ),
    /* Nothing is known of M, and nothing says so. */
    (
      "a type member without a definition",
      "let a : { type M; let x : M } = { type M = Int; let x = 1 } in a.x && true",
      [],
    ),
    (
      "Option without its parameter",
      "let x : Option = None in x",
      [
        "Option: Expected a type, but found a type function of kind Type -> Type; apply it to type arguments, e.g. T(Int)",
      ],
    ),
    (
      "a second name for a library",
      "module Lib = { let slider = { let expand = fun x : Int -> x } } in module N = Lib in N.slider.expand(3) + 1",
      [],
    ),
    (
      "modules three deep",
      "module Lib = { module I = { let slider = { let x = 1 }}} in Lib.I.slider.x + 1",
      [],
    ),
    (
      "what a view emits",
      "type Html(a) = + Text(String) + Button(a, [Html(a)]) in let view : Int -> Html(Int) = fun m -> Button(\"no\", []) in 1",
      ["\"no\": Expecting type Int but got inconsistent type String"],
    ),
  ]
  |> List.map(~f=((name, program, errors)) =>
       Alcotest.test_case(name, `Quick, () =>
         Alcotest.(check(list(string)))(
           program,
           errors,
           errors_of(Test_Statics_Prelude.parse_exp(program)),
         )
       )
     );

let slides =
  List.concat([
    slide(
      ~wrong=[],
      ~helpers=["shape"],
      "defined-slider",
      {hz|let pct : {type Model = Int; type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>} =
  {
  type Model = Int;
  type Action = Int;
  type Expansion = Int;
  let init = Pure(50);
  let update = fun _m : Model -> fun a : Action -> Pure(a);
  let view = fun m : Model -> Pure(
    Html.div(
      [Attr.style([("display", "flex"), ("gap", "0.5em"),
              ("align-items", "center"),
              ("font-family", "var(--code-font)"),
              ("font-size", "0.8em")])],
      [
        Html.input([
          Attr.type_("range"), Attr.min("0"), Attr.max("100"),
          Attr.value(string_of_int(m)),
          Attr.on_input(fun s -> int_of_string(s))
        ]),
        Html.text(string_of_int(m) ++ "%")
      ]
    ));
  let expand = Functional(fun m : Model -> m);
  let shape = Inline(20)
} in
(let u_ = pct in case u_.expand | Functional(f_) => f_(25) | Macro(_) => (? : u_.Expansion) end) + (let u_ = pct in case u_.expand | Functional(f_) => f_(75) | Macro(_) => (? : u_.Expansion) end)|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["shape"],
      "overview",
      {hz|let flag : {type Model = Bool; type Action = Bool; type Expansion = Bool; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>} =
  {
  type Model = Bool;
  type Action = Bool;
  type Expansion = Bool;
  let init = Pure(false);
  let update = fun _m : Model -> fun a : Action -> Pure(a);
  let view = fun m : Model -> Pure(
    Html.button(
      [Attr.on_click(if m then false else true),
       Attr.style([("font-family", "var(--code-font)"),
                   ("font-size", "0.8em")])],
      [Html.text(if m then "yes" else "no")]));
  let expand = Functional(fun m : Model -> m);
  let shape = Inline(5)
} in
((let u_ = flag in case u_.expand | Functional(f_) => f_(true) | Macro(_) => (? : u_.Expansion) end), (let u_ = flag in case u_.expand | Functional(f_) => f_(false) | Macro(_) => (? : u_.Expansion) end))|hz},
    ),
    slide(
      ~wrong=["m: Expecting type String but got inconsistent type Model"],
      ~helpers=["shape"],
      "functional-body",
      {hz|let count : {type Model = Int; type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>} =
  {
  type Model = Int;
  type Action = Int;
  type Expansion = Int;
  let init = Pure(0);
  let update = fun m : Model -> fun a : Action -> Pure(m + a);
  let view = fun m : Model -> Pure(Html.text(string_of_int(m)));
  let expand = Functional(fun m : Model -> string_length(m));
  let shape = Inline(4)
} in
(let u_ = count in case u_.expand | Functional(f_) => f_(3) | Macro(_) => (? : u_.Expansion) end)|hz},
    ),
    slide(
      ~wrong=["String: Expecting type Int but got inconsistent type String"],
      ~helpers=["shape"],
      "functional-model",
      {hz|let count : {type Model = Int; type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>} =
  {
  type Model = Int;
  type Action = Int;
  type Expansion = Int;
  let init = Pure(0);
  let update = fun m : Model -> fun a : Action -> Pure(m + a);
  let view = fun m : Model -> Pure(Html.text(string_of_int(m)));
  let expand = Functional(fun m : String -> 0);
  let shape = Inline(4)
} in
(let u_ = count in case u_.expand | Functional(f_) => f_(3) | Macro(_) => (? : u_.Expansion) end)|hz},
    ),
    slide(
      ~wrong=["m + 1: Expecting type String but got inconsistent type Int"],
      ~helpers=["shape"],
      "functional-result",
      {hz|let count : {type Model = Int; type Action = Int; type Expansion = String; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>} =
  {
  type Model = Int;
  type Action = Int;
  type Expansion = String;
  let init = Pure(0);
  let update = fun m : Model -> fun a : Action -> Pure(m + a);
  let view = fun m : Model -> Pure(Html.text(string_of_int(m)));
  let expand = Functional(fun m : Model -> m + 1);
  let shape = Inline(4)
} in
(let u_ = count in case u_.expand | Functional(f_) => f_(3) | Macro(_) => (? : u_.Expansion) end)|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["shape"],
      "macro-not-a-function",
      {hz|let zero : {type Model = (a = SpliceRef); type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>} =
  {
  type Model = (a = SpliceRef);
  type Action = Int;
  type Expansion = Int;
  let init =
    let Pure( a ) = new_splice((IntT, Some(IntLit(1)))) in
    Pure((a = a));
  let update = fun m : Model -> fun _a : Action -> Pure(m);
  let view = fun m : Model ->
    let Pure( e ) = editor((m.a, FixedWidth(6))) in
    Pure(Html.div([], [Html.text("a = "), e]));
  let expand = Macro(fun m : Model -> (quote_( 0 ), [m.a]));
  let shape = Inline(12)
} in
(let u_ = zero in (? : u_.Expansion))|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["shape"],
      "macro-parameter",
      {hz|let bang : {type Model = (a = SpliceRef); type Action = Int; type Expansion = String; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>} =
  {
  type Model = (a = SpliceRef);
  type Action = Int;
  type Expansion = String;
  let init =
    let Pure( a ) = new_splice((IntT, Some(IntLit(1)))) in
    Pure((a = a));
  let update = fun m : Model -> fun _a : Action -> Pure(m);
  let view = fun m : Model ->
    let Pure( e ) = editor((m.a, FixedWidth(6))) in
    Pure(Html.div([], [Html.text("a = "), e]));
  let expand = Macro(fun m : Model -> (quote_( fun a : String -> a ++ "!" ), [m.a]));
  let shape = Inline(12)
} in
((let u_ = bang in (? : u_.Expansion)), (let u_ = bang in (? : u_.Expansion)))|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["shape"],
      "macro-result",
      {hz|let inc : {type Model = (a = SpliceRef); type Action = Int; type Expansion = String; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>} =
  {
  type Model = (a = SpliceRef);
  type Action = Int;
  type Expansion = String;
  let init =
    let Pure( a ) = new_splice((IntT, Some(IntLit(1)))) in
    Pure((a = a));
  let update = fun m : Model -> fun _a : Action -> Pure(m);
  let view = fun m : Model ->
    let Pure( e ) = editor((m.a, FixedWidth(6))) in
    Pure(Html.div([], [Html.text("a = "), e]));
  let expand = Macro(fun m : Model -> (quote_( fun a -> a + 1 ), [m.a]));
  let shape = Inline(12)
} in
(let u_ = inc in (? : u_.Expansion))|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["shape"],
      "context",
      {hz|let len : {type Model = (s = SpliceRef); type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>} =
  {
  type Model = (s = SpliceRef);
  type Action = Int;
  type Expansion = Int;
  let init =
    let Pure( s ) = new_splice((StringT, Some(StringLit("abc")))) in
    Pure((s = s));
  let update = fun m : Model -> fun _a : Action -> Pure(m);
  let view = fun m : Model ->
    let Pure( e ) = editor((m.s, FixedWidth(8))) in
    Pure(Html.div([], [Html.text("length of "), e]));
  let expand =
    Macro(fun m : Model -> (quote_( fun s -> string_length(s) ), [m.s]));
  let shape = Inline(20)
} in
let string_length = fun _s : String -> 0 in
let context = (let u_ = len in (? : u_.Expansion)) in
context|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["shape"],
      "capture",
      {hz|let x = 1 in
let add_ten : {type Model = (s = SpliceRef); type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>} =
  {
  type Model = (s = SpliceRef);
  type Action = Int;
  type Expansion = Int;
  let init =
    let Pure( s ) = new_splice((IntT, Some(IntLit(0)))) in
    Pure((s = s));
  let update = fun m : Model -> fun _a : Action -> Pure(m);
  let view = fun m : Model ->
    let Pure( e ) = editor((m.s, FixedWidth(6))) in
    Pure(Html.div([], [Html.text("s = "), e, Html.text(" + 10")]));
  let expand =
    Macro(fun m : Model ->
      (quote_( fun s -> let x = 10 in s + x ), [m.s]));
  let shape = Inline(16)
} in
let capture = (let u_ = add_ten in (? : u_.Expansion)) in
capture|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["gen", "list_of", "shape"],
      "abs",
      {hz|let two_abs : {type Model = (a = SpliceRef, b = SpliceRef); type Action = Int; type Expansion = [Int]; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let list_of; let gen; let shape>>} =
  {
  type Model = (a = SpliceRef, b = SpliceRef);
  type Action = Int;
  type Expansion = [Int];
  let init =
    let Pure( a ) = new_splice((IntT, Some(IntLit(1)))) in
    let Pure( b ) = new_splice((IntT, Some(IntLit(2)))) in
    Pure((a = a, b = b));
  let update = fun m : Model -> fun _a : Action -> Pure(m);
  let view = fun m : Model ->
    let Pure( a ) = editor((m.a, FixedWidth(4))) in
    let Pure( b ) = editor((m.b, FixedWidth(4))) in
    Pure(Html.div([], [Html.text("["), a, Html.text(", "), b, Html.text("]")]));
  let list_of = fun vars : [Exp] ->
    case vars
    | [] => quote_( [] )
    | v :: rest => quote_( unquote_( v ) :: unquote_( list_of(rest) ) )
    end;
  let gen = fun vars : [Exp] -> fun i : Int ->
    if i == 2 then list_of(vars)
    else Abs(fun v -> gen(vars @ [v])(i + 1));
  let expand = Macro(fun m : Model -> (gen([])(0), [m.a, m.b]));
  let shape = Inline(16)
} in
let hygienic = (let u_ = two_abs in (? : u_.Expansion)) in
hygienic|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["gen", "list_of", "shape"],
      "generated-binders",
      {hz|let two : {type Model = (a = SpliceRef, b = SpliceRef); type Action = Int; type Expansion = [Int]; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let list_of; let gen; let shape>>} =
  {
  type Model = (a = SpliceRef, b = SpliceRef);
  type Action = Int;
  type Expansion = [Int];
  let init =
    let Pure( a ) = new_splice((IntT, Some(IntLit(1)))) in
    let Pure( b ) = new_splice((IntT, Some(IntLit(2)))) in
    Pure((a = a, b = b));
  let update = fun m : Model -> fun _a : Action -> Pure(m);
  let view = fun m : Model ->
    let Pure( a ) = editor((m.a, FixedWidth(4))) in
    let Pure( b ) = editor((m.b, FixedWidth(4))) in
    Pure(Html.div([], [Html.text("["), a, Html.text(", "), b, Html.text("]")]));
  let list_of = fun vars : [Exp] ->
    case vars
    | [] => quote_( [] )
    | v :: rest => quote_( unquote_( v ) :: unquote_( list_of(rest) ) )
    end;
  let gen = fun vars : [Exp] -> fun i : Int ->
    if i == 2 then list_of(vars)
    else Lambda(("x", gen(vars @ [Ident("x")])(i + 1)));
  let expand = Macro(fun m : Model -> (gen([])(0), [m.a, m.b]));
  let shape = Inline(16)
} in
let named = (let u_ = two in (? : u_.Expansion)) in
named|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["shape"],
      "splices-in-text",
      {hz|let pair : {type Model = (a = SpliceRef, b = SpliceRef); type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>} =
  {
  type Model = (a = SpliceRef, b = SpliceRef);
  type Action = Int;
  type Expansion = Int;
  let init =
    let Pure( a ) = new_splice((IntT, Some(IntLit(0)))) in
    let Pure( b ) = new_splice((IntT, Some(IntLit(0)))) in
    Pure((a = a, b = b));
  let update = fun m : Model -> fun _a : Action -> Pure(m);
  let view = fun m : Model ->
    let Pure( ea ) = editor((m.a, FixedWidth(6))) in
    let Pure( eb ) = editor((m.b, FixedWidth(6))) in
    Pure(Html.div([], [ea, Html.text(" + "), eb]));
  let expand =
    Macro(fun m : Model -> (quote_( fun a -> fun b -> a + b ), [m.a, m.b]));
  let shape = Inline(20)
} in
let x = 4 in
let by_hand = (let u_ = pair in (? : u_.Expansion)) in
let projected = (let u_ = pair in (? : u_.Expansion)) in
(by_hand, projected)|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["lock", "row", "shape"],
      "lockable-cell",
      {hz|type Cell = + Frozen(Int, SpliceRef) + Live(SpliceRef) in
type Reading = + Locked(Int) + Unlocked(Int) in
let lockable : {type Model = Cell; type Action = + Lock(Int) + Unlock; type Expansion = Reading; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let row; let lock; let shape>>} =
  {
  type Model = Cell;
  type Action = + Lock(Int) + Unlock;
  type Expansion = Reading;
  let init =
    let Pure( r ) = new_splice((IntT, Some(IntLit(0)))) in
    Pure(Live(r));
  let update = fun m : Model -> fun a : Action -> Pure(
    case (m, a)
    | (Live(r), Lock(n)) => Frozen(n, r)
    | (Frozen(_, r), Unlock) => Live(r)
    | _ => m
    end);
  let row = fun items ->
    Html.div(
      [Attr.style([("display", "flex"), ("gap", "0.4em"),
                   ("align-items", "center"),
                   ("font-family", "var(--code-font)"),
                   ("font-size", "0.8em")])],
      items);
  let lock = fun (glyph, act) : (String, Action) ->
    Html.button([Attr.on_click(act)], [Html.text(glyph)]);
  let view = fun m : Model ->
    case m
    | Frozen(n, _) => Pure(row([Html.text(string_of_int(n)), lock(("🔒", Unlock))]))
    | Live(r) =>
      let Pure( v ) = eval_splice(r) in
      Pure(
        row(
          [Html.splice(r),
           case v
           | Some(Val(n)) => lock(("🔓", Lock(n)))
           | _ =>
             Html.span(
               [Attr.style([("opacity", "0.4")])],
               [Html.text("🔓")])
           end]))
    end;
  let expand = Macro(fun m : Model ->
    case m
    | Frozen(n, _) =>
      (quote_(
         type R = + Locked(Int) + Unlocked(Int) in
         Locked(unquote_( IntLit(n) ))
       ),
       [])
    | Live(r) =>
      (quote_(
         type R = + Locked(Int) + Unlocked(Int) in
         fun x -> Unlocked(x)
       ),
       [r])
    end);
  let shape = Inline(12)
} in
let (cell) = (let u_ = lockable in (? : u_.Expansion)) in
cell|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["shape"],
      "parameters",
      {hz|let slider : (? -> {type Model = Int; type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>}) =
  fun (lo, hi) : (Int, Int) -> {
  type Model = Int;
  type Action = Int;
  type Expansion = Int;
  let init = Pure((lo + hi) / 2);
  let update = fun _m : Model -> fun a : Action -> Pure(a);
  let view = fun m : Model -> Pure(
    Html.div(
      [Attr.style([("display", "flex"), ("gap", "0.5em"),
              ("align-items", "center"),
              ("font-family", "var(--code-font)"),
              ("font-size", "0.8em")])],
      [
        Html.text(string_of_int(lo)),
        Html.input([
          Attr.type_("range"),
          Attr.min(string_of_int(lo)), Attr.max(string_of_int(hi)),
          Attr.value(string_of_int(m)),
          Attr.on_input(fun s -> int_of_string(s))
        ]),
        Html.text(string_of_int(hi) ++ ": " ++ string_of_int(m))
      ]
    ));
  let expand = Functional(fun m : Model -> m);
  let shape = Inline(28)
} in
let percent = slider(0, 100) in
let die = slider(1, 6) in
(let u_ = percent in case u_.expand | Functional(f_) => f_(25) | Macro(_) => (? : u_.Expansion) end) + (let u_ = die in case u_.expand | Functional(f_) => f_(3) | Macro(_) => (? : u_.Expansion) end)|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["button", "shape"],
      "either-unknown",
      {hz|let either : {type Model = (a_label=String, b_label=String, on_a=Bool,
                a=SpliceRef, b=SpliceRef); type Action = Bool; type Expansion = ?; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let button; let shape>>} =
  {
  type Model = (a_label=String, b_label=String, on_a=Bool,
                a=SpliceRef, b=SpliceRef);
  type Action = Bool;
  type Expansion = ?;
  let init =
    let Pure( a ) = new_splice((AnyT, None)) in
    let Pure( b ) = new_splice((AnyT, None)) in
    Pure((a_label="a", b_label="b", on_a=true, a=a, b=b));
  let update = fun m : Model -> fun on_a : Action ->
    Pure((a_label=m.a_label, b_label=m.b_label, on_a=on_a, a=m.a, b=m.b));
  let button = fun (label, pressed, choose) : (String, Bool, Bool) ->
    Html.button(
      [Attr.on_click(choose),
       Attr.style([("font-family", "var(--code-font)"),
                   ("font-size", "0.9em"),
                   ("font-weight", if pressed then "bold" else "normal"),
                   ("background", if pressed then "#3e2723" else "#f3efe6"),
                   ("color", if pressed then "#fdfcf7" else "#3e2723"),
                   ("border", "1px solid #5d4037"),
                   ("border-radius", "3px")])],
      [Html.text(label)]);
  let view = fun m : Model ->
    let Pure( a ) = editor((m.a, FixedWidth(10))) in
    let Pure( b ) = editor((m.b, FixedWidth(10))) in
    let case_ = fun (label, pressed, choose, ed) ->
      Html.div([Attr.style([("display", "flex"), ("gap", "0.3em"),
                            ("align-items", "center"),
                            ("opacity", if pressed then "1" else "0.55")])],
               [button((label, pressed, choose)), ed]) in
    Pure(
      Html.div(
        [Attr.style([("display", "flex"), ("gap", "0.8em"),
                     ("align-items", "center"),
                     ("font-size", "0.8em")])],
        [case_((m.a_label, m.on_a, true, a)),
         case_((m.b_label, if m.on_a then false else true, false, b))]));
  let expand = Macro(fun m : Model ->
    (if m.on_a then quote_( fun a -> fun _ -> a )
     else quote_( fun _ -> fun b -> b ),
     [m.a, m.b]));
  let shape = Inline(44)
} in
let n = (let u_ = either in (? : u_.Expansion)) in
let s = (let u_ = either in (? : u_.Expansion)) in
(n + 1, s ++ "!")|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["button", "shape"],
      "either-typed",
      {hz|let either : (poly A -> {type Model = (a_label=String, b_label=String, on_a=Bool,
                a=SpliceRef, b=SpliceRef); type Action = Bool; type Expansion = A; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let button; let shape>>}) =
  typfun A -> {
  type Model = (a_label=String, b_label=String, on_a=Bool,
                a=SpliceRef, b=SpliceRef);
  type Action = Bool;
  type Expansion = A;
  let init =
    let Pure( a ) = new_splice((AnyT, None)) in
    let Pure( b ) = new_splice((AnyT, None)) in
    Pure((a_label="a", b_label="b", on_a=true, a=a, b=b));
  let update = fun m : Model -> fun on_a : Action ->
    Pure((a_label=m.a_label, b_label=m.b_label, on_a=on_a, a=m.a, b=m.b));
  let button = fun (label, pressed, choose) : (String, Bool, Bool) ->
    Html.button(
      [Attr.on_click(choose),
       Attr.style([("font-family", "var(--code-font)"),
                   ("font-size", "0.9em"),
                   ("font-weight", if pressed then "bold" else "normal"),
                   ("background", if pressed then "#3e2723" else "#f3efe6"),
                   ("color", if pressed then "#fdfcf7" else "#3e2723"),
                   ("border", "1px solid #5d4037"),
                   ("border-radius", "3px")])],
      [Html.text(label)]);
  let view = fun m : Model ->
    let Pure( a ) = editor((m.a, FixedWidth(10))) in
    let Pure( b ) = editor((m.b, FixedWidth(10))) in
    let case_ = fun (label, pressed, choose, ed) ->
      Html.div([Attr.style([("display", "flex"), ("gap", "0.3em"),
                            ("align-items", "center"),
                            ("opacity", if pressed then "1" else "0.55")])],
               [button((label, pressed, choose)), ed]) in
    Pure(
      Html.div(
        [Attr.style([("display", "flex"), ("gap", "0.8em"),
                     ("align-items", "center"),
                     ("font-size", "0.8em")])],
        [case_((m.a_label, m.on_a, true, a)),
         case_((m.b_label, if m.on_a then false else true, false, b))]));
  let expand = Macro(fun m : Model ->
    (if m.on_a then quote_( fun a -> fun _ -> a )
     else quote_( fun _ -> fun b -> b ),
     [m.a, m.b]));
  let shape = Inline(44)
} in
let either_int = either@<Int> in
let either_str = either@<String> in
let n = (let u_ = either_int in (? : u_.Expansion)) in
let s = (let u_ = either_str in (? : u_.Expansion)) in
(n + 1, s ++ "!")|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["selected", "shape"],
      "result-view",
      {hz|let sheet : {type Model = (sel = Int, a = SpliceRef, b = SpliceRef, c = SpliceRef); type Action = Int; type Expansion = (Int, Int, Int); let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let selected; let shape>>} =
  {
  type Model = (sel = Int, a = SpliceRef, b = SpliceRef, c = SpliceRef);
  type Action = Int;
  type Expansion = (Int, Int, Int);
  let init =
    let Pure( a ) = new_splice(IntT, Some(IntLit(1))) in
    let Pure( b ) = new_splice(IntT, Some(IntLit(2))) in
    let Pure( c ) = new_splice(IntT, Some(IntLit(3))) in
    Pure((sel = 0, a = a, b = b, c = c));
  let update = fun m : Model -> fun i : Action ->
    Pure((sel = i, a = m.a, b = m.b, c = m.c));
  let selected = fun m : Model ->
    if m.sel == 0 then m.a else if m.sel == 1 then m.b else m.c;
  let view = fun m : Model ->
    let Pure( bar ) = editor((selected(m), FixedWidth(16))) in
    let Pure( ra ) = result_view((m.a, FixedWidth(6))) in
    let Pure( rb ) = result_view((m.b, FixedWidth(6))) in
    let Pure( rc ) = result_view((m.c, FixedWidth(6))) in
    let shown = fun r ->
      case r
      | Some(h) => h
      | None => Html.text("-")
      end
    in
    let cell = fun (i, name, r) ->
      Html.div(
        [Attr.on_click(i),
         Attr.style([("display", "flex"), ("gap", "0.4em"),
                     ("padding", "0.1em 0.4em"), ("cursor", "pointer"),
                     ("border", if i == m.sel then "1px solid currentColor"
                                else "1px solid transparent")])],
        [Html.text(name), shown(r)])
    in
    Pure(
      Html.div(
        [Attr.style([("display", "flex"), ("flex-direction", "column"),
                     ("gap", "0.3em"),
                     ("font-family", "var(--code-font)"),
                     ("font-size", "0.8em")])],
        [Html.div([Attr.style([("display", "flex"), ("gap", "0.4em")])],
           [Html.text(if m.sel == 0 then "a =" else if m.sel == 1 then "b =" else "c ="),
            bar]),
         Html.div([Attr.style([("display", "flex"), ("gap", "0.6em")])],
           [cell((0, "a", ra)), cell((1, "b", rb)), cell((2, "c", rc))])]));
  let expand =
    Macro(fun m : Model ->
      (quote_( fun a -> fun b -> fun c -> (a, b, c) ), [m.a, m.b, m.c]));
  let shape = Block(36, 3)
} in
let price = 12 in
let qty = 3 in
(let u_ = sheet in (? : u_.Expansion))|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["css", "dot_x", "dot_y", "pick", "shape"],
      "color-picker",
      {hz|let hwb : {type Model = (Int, Int, Int); type Action = Model; type Expansion = String; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let css; let pick; let dot_x; let dot_y; let shape>>} =
  {
  type Model = (Int, Int, Int);
  type Action = Model;
  type Expansion = String;
  let css = fun (h, w, b) : Model ->
    "hwb(" ++ string_of_int(h) ++ " "
    ++ string_of_int(w) ++ "% "
    ++ string_of_int(b) ++ "%)";
  let pick = fun (h, x, y) ->
    let b = y * 100 / 92 in
    (h, (150 - x) * (100 - b) / 150, b);
  let dot_x = fun (w, b) ->
    if b == 100 then 0 else 150 - 150 * w / (100 - b);
  let dot_y = fun b -> b * 92 / 100;
  let init = Pure((160, 25, 10));
  let update = fun _m : Model -> fun a : Action -> Pure(a);
  let view = fun (h, w, b) : Model -> Pure(
    Html.div(
      [Attr.style([("display", "flex"), ("flex-direction", "column"),
              ("gap", "0.35em"),
              ("font-family", "var(--code-font)"),
              ("font-size", "0.75em"), ("padding", "2px")])],
      [
        Html.div(
          [Attr.style([("width", "150px"), ("height", "92px"),
                  ("position", "relative"),
                  ("cursor", "crosshair"),
                  ("border-radius", "3px"),
                  ("background",
                   "linear-gradient(to top, #000, transparent), "
                   ++ "linear-gradient(to right, #fff, hsl("
                   ++ string_of_int(h) ++ " 100% 50%))")]),
           Attr.on_click_at(fun (x, y) -> pick((h, x, y)))],
          [
            Html.div(
              [Attr.style([("position", "absolute"),
                      ("left",
                       string_of_int(dot_x((w, b)) - 4) ++ "px"),
                      ("top", string_of_int(dot_y(b) - 4) ++ "px"),
                      ("width", "8px"), ("height", "8px"),
                      ("border-radius", "50%"),
                      ("border", "2px solid #fff"),
                      ("box-shadow", "0 0 2px #000"),
                      ("pointer-events", "none")])],
              []
            )
          ]
        ),
        Html.div(
          [Attr.style([("display", "flex"), ("gap", "0.5em"),
                  ("align-items", "center")])],
          [
            Html.div(
              [Attr.style([("width", "26px"), ("height", "14px"),
                      ("border-radius", "7px"),
                      ("border", "1px solid var(--border-soft)"),
                      ("background", css((h, w, b)))])],
              []
            ),
            Html.input([
              Attr.type_("range"), Attr.min("0"), Attr.max("359"),
              Attr.value(string_of_int(h)),
              Attr.on_input(fun s -> (int_of_string(s), w, b)),
              Attr.style([("width", "118px"), ("margin", "0"),
                     ("background",
                      "linear-gradient(to right, #f00, #ff0, #0f0, "
                      ++ "#0ff, #00f, #f0f, #f00)")])
            ])
          ]
        )
      ]
    ));
  let expand = Functional(fun m : Model -> css(m));
  let shape = Tab(16, 5)
} in
((let u_ = hwb in case u_.expand | Functional(f_) => f_(160, 25, 10) | Macro(_) => (? : u_.Expansion) end), (let u_ = hwb in case u_.expand | Functional(f_) => f_(280, 5, 40) | Macro(_) => (? : u_.Expansion) end))|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=[
        "dot",
        "dots",
        "has_edge",
        "len",
        "line_of",
        "lines",
        "near",
        "pick",
        "set_at",
        "shape",
      ],
      "graph-editor",
      {hz|type Graph = ([(Int, Int)], [(Int, Int)]) in
let graph : {type Model = ([(Int, Int)], [(Int, Int)], Int, Int, Bool); type Action = + Down(Int, Int) + MoveTo(Int, Int) + Up + Clear; type Expansion = Graph; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let len; let near; let pick; let set_at; let has_edge; let dot; let line_of; let dots; let lines; let shape>>} =
  {
  type Model = ([(Int, Int)], [(Int, Int)], Int, Int, Bool);
  type Action = + Down(Int, Int) + MoveTo(Int, Int) + Up + Clear;
  type Expansion = Graph;
  let init = Pure(([(40, 40), (150, 40), (95, 115)], [(0, 1), (1, 2)], -1, -1, false));
  let len : [(Int, Int)] -> Int = fun xs -> case xs | [] => 0 | _ :: tl => 1 + len(tl) end;
  let near : ([(Int, Int)], Int, Int, Int) -> Int =
    fun nodes, x, y, i ->
      case nodes
      | [] => -1
      | (nx, ny) :: tl =>
        let dx = nx - x in let dy = ny - y in
        if dx * dx + dy * dy <= 256 then i else near(tl, x, y, i + 1)
      end;
  let pick : ([(Int, Int)], Int) -> (Int, Int) =
    fun xs, i -> case xs | [] => (0, 0) | hd :: tl => if i <= 0 then hd else pick(tl, i - 1) end;
  let set_at : ([(Int, Int)], Int, (Int, Int)) -> [(Int, Int)] =
    fun xs, i, p ->
      case xs
      | [] => []
      | hd :: tl => if i <= 0 then p :: tl else hd :: set_at(tl, i - 1, p)
      end;
  let has_edge : ([(Int, Int)], (Int, Int)) -> Bool =
    fun edges, e -> case edges | [] => false | hd :: tl => hd == e || has_edge(tl, e) end;
  let update = fun m : Model -> fun a : Action -> Pure(
    let (nodes, edges, sel, drag, moved) = m in
    case a
    | Clear => ([], [], -1, -1, false)
    | Down(x, y) =>
      let hit = near(nodes, x, y, 0) in
      if hit == -1 then (nodes @ [(x, y)], edges, sel, len(nodes), true)
      else (nodes, edges, sel, hit, false)
    | MoveTo(x, y) =>
      if drag == -1 then m
      else if moved then (set_at(nodes, drag, (x, y)), edges, sel, drag, true)
      else
        let (nx, ny) = pick(nodes, drag) in
        let dx = nx - x in let dy = ny - y in
        if dx * dx + dy * dy > 16
        then (set_at(nodes, drag, (x, y)), edges, sel, drag, true)
        else m
    | Up =>
      if drag == -1 then m
      else if moved then (nodes, edges, sel, -1, false)
      else if sel == -1 then (nodes, edges, drag, -1, false)
      else if sel == drag then (nodes, edges, -1, -1, false)
      else
        let e = if sel < drag then (sel, drag) else (drag, sel) in
        if has_edge(edges, e) then (nodes, edges, -1, -1, false)
        else (nodes, edges @ [e], -1, -1, false)
    end);
  let dot = fun (p, i, sel) ->
    let (x, y) = p in
    Html.node("circle", [Attr.create("cx", string_of_int(x)), Attr.create("cy", string_of_int(y)), Attr.create("r", "10"), Attr.create("fill", if i == sel then "coral" else "teal")], []);
  let line_of = fun (nodes, e) ->
    let (a, b) = e in
    let (x1, y1) = pick(nodes, a) in
    let (x2, y2) = pick(nodes, b) in
    Html.node("line", [Attr.create("x1", string_of_int(x1)), Attr.create("y1", string_of_int(y1)), Attr.create("x2", string_of_int(x2)), Attr.create("y2", string_of_int(y2)), Attr.create("stroke", "#888"), Attr.create("stroke-width", "2")], []);
  let dots : ([(Int, Int)], Int, Int) -> [Html.T] =
    fun nodes, i, sel -> case nodes | [] => [] | hd :: tl => dot((hd, i, sel)) :: dots(tl, i + 1, sel) end;
  let lines : ([(Int, Int)], [(Int, Int)]) -> [Html.T] =
    fun nodes, edges -> case edges | [] => [] | hd :: tl => line_of((nodes, hd)) :: lines(nodes, tl) end;
  let view = fun m : Model -> Pure(
    let (nodes, edges, sel, _, _) = m in
    Html.div([], [
      Html.node("svg", [Attr.create("viewBox", "0 0 200 150"), Attr.width("200"), Attr.height("150"), Attr.style([("border", "1px solid #ccc"), ("background", "#fafafa")]), Attr.on_mouse_down_at(fun (x, y) -> Down(x, y)), Attr.on_mouse_move_at(fun (x, y) -> MoveTo(x, y)), Attr.on_mouse_up_at(fun _ -> Up)], lines(nodes, edges) @ dots(nodes, 0, sel)),
      Html.div([], [Html.button([Attr.on_click(Clear)], [Html.text("clear")]), Html.text(string_of_int(len(nodes)) ++ " nodes, " ++ string_of_int(len(edges)) ++ " edges")])
    ]));
  let shape = Block(32, 8);
  let expand = Functional(fun m : Model ->
    let (nodes, edges, _, _, _) = m in
    (nodes, edges) : Graph)
} in
let counts : Graph -> (Int, Int) =
  fun g ->
    let (nodes, edges) = g in
    let len : [(Int, Int)] -> Int = fun xs -> case xs | [] => 0 | _ :: tl => 1 + len(tl) end in
    (len(nodes), len(edges))
in
let path3 : Graph = (let u_ = graph in case u_.expand | Functional(f_) => f_(([(30, 30), (100, 90), (170, 30)], [(0, 1), (1, 2)], -1, -1, false)) | Macro(_) => (? : u_.Expansion) end) in
let blank : Graph = (let u_ = graph in case u_.expand | Functional(f_) => f_(([], [], -1, -1, false)) | Macro(_) => (? : u_.Expansion) end) in
test counts(path3) == (3, 2) end;
test counts(blank) == (0, 0) end;
[counts(path3), counts(blank)]|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["ballast", "bar", "button", "ms", "px", "shape", "strip"],
      "timings",
      {hz|type Reading = (gap=Float, worst=Float, n=Int) in
let latency : {type Model = (gap=Float, worst=Float, queue=Float, n=Int, prev=Float, load=Int); type Action = + Sample(Float, Float) + Load(Int) + Clear; type Expansion = Reading; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let px; let ms; let bar; let strip; let button; let ballast; let shape>>} =
  {
  type Model =
    (gap=Float, worst=Float, queue=Float, n=Int, prev=Float, load=Int);
  type Action = + Sample(Float, Float) + Load(Int) + Clear;
  type Expansion = Reading;
  let init = Pure(
    (gap=0.0, worst=0.0, queue=0.0, n=0, prev=0.0, load=0));
  let update = fun m : Model -> fun a : Action -> Pure(
    case a
    | Sample(t, q) =>
      let g = if m.n == 0 then 0.0 else t -. m.prev in
      (gap=g,
       worst=
         if g >. 2000.0 then m.worst
         else if m.worst <. g then g
         else m.worst,
       queue=q,
       n=m.n + 1,
       prev=t,
       load=m.load)
    | Load(k) =>
      (gap=m.gap, worst=m.worst, queue=m.queue, n=m.n, prev=m.prev, load=k)
    | Clear =>
      (gap=0.0, worst=0.0, queue=0.0, n=0, prev=0.0, load=m.load)
    end);
  let px = fun f : Float -> to_fixed((f, 0)) ++ "px";
  let ms = fun f : Float -> to_fixed((f, 1)) ++ " ms";
  let bar = fun (v, color) : (Float, String) ->
    let w = v /. 4.0 in
    Html.div(
      [Attr.style([("height", "6px"),
                   ("width", px(if w >. 240.0 then 240.0 else w)),
                   ("background", color)])],
      []);
  let strip = fun m : Model ->
    Html.div(
      [Attr.on_mouse_move(fun e -> Sample(e.occurred, e.handled -. e.occurred)),
       Attr.style([("height", "34px"),
                   ("border", "1px solid #5d4037"),
                   ("border-radius", "3px"),
                   ("background",
                    "repeating-linear-gradient(90deg, #f3efe6 0 8px, #e8e0cf 8px 16px)"),
                   ("cursor", "crosshair")])],
      [Html.div(
         [Attr.style([("font-size", "0.7em"), ("padding", "2px 4px"),
                      ("color", "#5d4037")])],
         [Html.text(if m.n == 0 then "drag here" else "")])]);
  let button = fun (k, current) : (Int, Int) ->
    let here = k == current in
    Html.button(
      [Attr.on_click(Load(k)),
       Attr.style([("font-size", "0.7em"),
                   ("background", if here then "#3e2723" else "#f3efe6"),
                   ("color", if here then "#fdfcf7" else "#3e2723"),
                   ("border", "1px solid #5d4037"),
                   ("border-radius", "3px")])],
      [Html.text(string_of_int(k))]);
  let ballast = fun m : Model ->
    Html.div(
      [Attr.style([("display", "flex"), ("flex-wrap", "wrap"),
                   ("gap", "1px"), ("max-height", "10px"),
                   ("overflow", "hidden")])],
      map((range((0, m.load)),
           fun _i -> Html.div(
             [Attr.style([("width", "2px"), ("height", "2px"),
                          ("background", "#cfd8dc")])],
             []))));
  let view = fun m : Model -> Pure(
    Html.div(
      [Attr.style([("display", "flex"), ("flex-direction", "column"),
                   ("gap", "0.2em"), ("font-family", "var(--code-font)")])],
      [strip(m),
       bar((m.gap, "#2e7d32")),
       bar((m.worst, "#c62828")),
       Html.div(
         [Attr.style([("font-size", "0.7em"), ("color", "#3e2723")])],
         [Html.text("gap " ++ ms(m.gap) ++ "   worst " ++ ms(m.worst)
                    ++ "   n=" ++ string_of_int(m.n))]),
       Html.div(
         [Attr.style([("font-size", "0.65em"), ("color", "#8d6e63")])],
         [Html.text("queue " ++ ms(m.queue) ++ " (coalesced, stays ~0)")]),
       Html.div(
         [Attr.style([("display", "flex"), ("gap", "0.2em"),
                      ("align-items", "center")])],
         [Html.div([Attr.style([("font-size", "0.7em")])],
                   [Html.text("load")]),
          button((0, m.load)),
          button((200, m.load)),
          button((800, m.load)),
          button((3000, m.load)),
          Html.button([Attr.on_click(Clear),
                       Attr.style([("font-size", "0.7em")])],
                      [Html.text("clear")])]),
       ballast(m)]));
  let expand = Functional(fun m : Model -> (gap=m.gap, worst=m.worst, n=m.n));
  let shape = Block(26, 7)
} in
let reading = (let u_ = latency in case u_.expand | Functional(f_) => f_((gap=0.0, worst=0.0, queue=0.0, n=0, prev=0.0, load=0)) | Macro(_) => (? : u_.Expansion) end) in
let budget = 16.0 in
(reading.n,
 to_fixed((reading.worst, 1)),
 if reading.worst >. budget then "over budget" else "within budget")|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=[
        "Params",
        "clamp",
        "init_from_params",
        "mood",
        "mouth",
        "params_from_model",
        "shape",
      ],
      "emotion",
      {hz|type Drag = + Idle + Held(Int, Int) in
type MoodIntensity = + Somewhat + Very in
type Mood = + Happy(MoodIntensity) + Sad(MoodIntensity) + Neutral in
type Params = Int in
let mood : {<<type Params = Int; >>type Model = (Int, Drag); type Action = + Down(Int) + MoveTo(Int) + Up; type Expansion = Mood; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let clamp; let params_from_model; let init_from_params; let mood; let mouth; let shape>>} =
  {
  type Model = (Int, Drag);
  type Action = + Down(Int) + MoveTo(Int) + Up;
  type Expansion = Mood;
  let init = Pure((50, Idle));
  let clamp = fun n -> if n < 0 then 0 else if n > 100 then 100 else n;
  type Params = Int;
  let params_from_model = fun (v, _drag) : Model -> v;
  let init_from_params = fun (p, _old) : (Params, Model) -> (clamp(p), Idle);
  let update = fun (v, drag) : Model -> fun a : Action -> Pure(
    case a
    | Down(y) => (v, Held(v, y))
    | MoveTo(y) =>
      case drag
      | Idle => (v, drag)
      | Held(v0, y0) => (clamp(v0 + 2 * (y - y0)), drag)
      end
    | Up => (v, Idle)
    end);
  let mood = fun (v, _drag) : Model ->
    if v < 20 then Sad(Very)
    else if v < 40 then Sad(Somewhat)
    else if v < 60 then Neutral
    else if v < 80 then Happy(Somewhat)
    else Happy(Very);
  let mouth = fun v ->
    "M60 130 Q100 " ++ string_of_int(90 + 4 * v / 5) ++ " 140 130";
  let view = fun (v, _drag) : Model -> Pure(
    Html.div(
      [Attr.create("data-hint", "drag up/down"),
       Attr.style([("cursor", "ns-resize")])],
      [
        Html.node("svg",
          [Attr.create("viewBox", "0 0 200 200"),
           Attr.width("92"), Attr.height("92"),
           Attr.on_mouse_down_at(fun (_x, y) -> Down(y)),
           Attr.on_mouse_move_at(fun (_x, y) -> MoveTo(y)),
           Attr.on_mouse_up_at(fun _p -> Up)],
          [
            Html.node("circle",
              [Attr.create("cx", "100"), Attr.create("cy", "100"), Attr.create("r", "90"),
               Attr.create("fill", "gold"), Attr.create("stroke", "black")], []),
            Html.node("circle",
              [Attr.create("cx", "65"), Attr.create("cy", "80"), Attr.create("r", "10")], []),
            Html.node("circle",
              [Attr.create("cx", "135"), Attr.create("cy", "80"), Attr.create("r", "10")], []),
            Html.node("path",
              [Attr.create("d", mouth(v)), Attr.create("stroke", "black"),
               Attr.create("fill", "transparent"), Attr.create("stroke-width", "5")], [])
          ])
      ]
    ));
  let expand = Functional(fun m : Model -> mood(m));
  let shape = Tab(10, 4)
} in
let greeting = fun m : Mood ->
  case m
  | Happy(Very) => "What a day!"
  | Happy(Somewhat) => "Not bad at all."
  | Neutral => "Steady on."
  | Sad(Somewhat) => "Hang in there."
  | Sad(Very) => "Sorry it's rough."
  end in
greeting(let (mood) = (let u_ = mood in case u_.expand | Functional(f_) => f_(85, Idle) | Macro(_) => (? : u_.Expansion) end) in mood)|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=[
        "clamp",
        "color",
        "css",
        "hsl_string",
        "hue_rgb",
        "render",
        "rgb_string",
        "shape",
        "swatch",
        "to_hsl",
        "to_rgb",
      ],
      "expansion",
      {hz|type Format = + Rgb + Hsl + Hwb in
type Rgb = (r=Int, g=Int, b=Int) in
type Hsl = (h=Int, s=Int, l=Int) in
type Hwb = (h=Int, w=Int, b=Int) in
type Color = (rgb=Rgb, hsl=Hsl, hwb=Hwb) in
let ramp : {type Model = Hwb; type Action = Hwb; type Expansion = Format -> Int -> String; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let clamp; let hue_rgb; let to_rgb; let to_hsl; let color; let css; let swatch; let rgb_string; let hsl_string; let render; let shape>>} =
  {
  type Model = Hwb;
  type Action = Hwb;
  type Expansion = Format -> Int -> String;
  let clamp = fun n : Int -> if n < 0 then 0 else if n > 100 then 100 else n;
  let hue_rgb = fun h : Int ->
    let sector = h / 60 in
    let up = (h - sector * 60) * 255 / 60 in
    let down = 255 - up in
    if sector == 0 then (r=255, g=up, b=0)
    else if sector == 1 then (r=down, g=255, b=0)
    else if sector == 2 then (r=0, g=255, b=up)
    else if sector == 3 then (r=0, g=down, b=255)
    else if sector == 4 then (r=up, g=0, b=255)
    else (r=255, g=0, b=down);
  let to_rgb = fun c : Hwb ->
    if c.w + c.b >= 100 then
      let grey = c.w * 255 / (c.w + c.b) in (r=grey, g=grey, b=grey)
    else
      let pure = hue_rgb(c.h) in
      let span = 100 - c.w - c.b in
      let mix = fun v : Int -> v * span / 100 + c.w * 255 / 100 in
      (r=mix(pure.r), g=mix(pure.g), b=mix(pure.b));
  let to_hsl = fun c : Hwb ->
    let value = 100 - c.b in
    if value == 0 then (h=c.h, s=0, l=0)
    else
      let sat_v = 100 - c.w * 100 / value in
      let l = value * (200 - sat_v) / 200 in
      let edge = if l < 100 - l then l else 100 - l in
      (h=c.h, s=if edge == 0 then 0 else (value - l) * 100 / edge, l=l);
  let color = fun c : Hwb -> (rgb=to_rgb(c), hsl=to_hsl(c), hwb=c);
  let css = fun c : Hwb ->
    "hwb(" ++ string_of_int(c.h) ++ " "
    ++ string_of_int(c.w) ++ "% " ++ string_of_int(c.b) ++ "%)";
  let init = Pure((h=200, w=20, b=10));
  let update = fun _m : Model -> fun a : Action -> Pure(a);
  let swatch = fun c : Hwb ->
    Html.div([Attr.style([("width", "18px"), ("height", "18px"),
                          ("border", "1px solid black"),
                          ("background", css(c))])], []);
  let view = fun m : Model -> Pure(
    Html.div(
      [Attr.style([("display", "flex"), ("gap", "0.4em"),
                   ("align-items", "center")])],
      [Html.input([Attr.type_("range"), Attr.min("0"), Attr.max("360"),
                   Attr.value(string_of_int(m.h)),
                   Attr.on_input(fun s -> (h=int_of_string(s), w=m.w, b=m.b))]),
       swatch(m),
       swatch((h=m.h, w=clamp(m.w + 35), b=m.b))]));
  let rgb_string = fun c : Rgb ->
    "rgb(" ++ string_of_int(c.r) ++ " " ++ string_of_int(c.g)
    ++ " " ++ string_of_int(c.b) ++ ")";
  let hsl_string = fun c : Hsl ->
    "hsl(" ++ string_of_int(c.h) ++ " " ++ string_of_int(c.s)
    ++ "% " ++ string_of_int(c.l) ++ "%)";
  let render = fun (fmt, c) : (Format, Color) ->
    case fmt
    | Rgb => rgb_string(c.rgb)
    | Hsl => hsl_string(c.hsl)
    | Hwb => css(c.hwb)
    end;
  let expand = Functional(fun m : Model ->
    fun fmt : Format -> fun k : Int ->
      render((fmt, color((h=m.h, w=clamp(m.w + k), b=m.b)))));
  let shape = Inline(14)
} in
let good : {type Model = Int; type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>} =
  {
  type Model = Int;
  type Action = Int;
  type Expansion = Int;
  let init = Pure(3);
  let update = fun _m : Model -> fun a : Action -> Pure(a);
  let view = fun m : Model ->
    Pure(Html.text(string_of_int(m)));
  let expand = Functional(fun m : Model -> m);
  let shape = Inline(3)
} in
let shade = (let u_ = ramp in case u_.expand | Functional(f_) => f_((h=200, w=20, b=10)) | Macro(_) => (? : u_.Expansion) end) in
let in_hsl = shade(Hsl) in
(in_hsl(25),
 in_hsl(50),
 shade(Rgb)(25),
 shade(Hwb)(0),
 (let u_ = good in case u_.expand | Functional(f_) => f_(3) | Macro(_) => (? : u_.Expansion) end) + 1)|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["shape"],
      "splices-mvp",
      {hz|let between : {type Model = (pct=Int, lo=SpliceRef, hi=SpliceRef); type Action = + Slide(Int); type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>} =
  {
  type Model = (pct=Int, lo=SpliceRef, hi=SpliceRef);
  type Action = + Slide(Int);
  type Expansion = Int;
  let init =
    let Pure( lo ) = new_splice((IntT, Some(IntLit(0)))) in
    let Pure( hi ) = new_splice((IntT, Some(IntLit(100)))) in
    Pure((pct=50, lo=lo, hi=hi));
  let update = fun m : Model -> fun a : Action -> Pure(
    case a
    | Slide(p) => (pct=p, lo=m.lo, hi=m.hi)
    end);
  let view = fun m : Model ->
    let Pure( lo ) = eval_splice(m.lo) in
    let Pure( hi ) = eval_splice(m.hi) in
    let result =
      case (lo, hi)
      | (Some(Val(l)), Some(Val(h))) =>
        string_of_int(l + (h - l) * m.pct / 100)
      | _ => "?"
      end
    in
    Pure(
      Html.div(
        [Attr.style([("display", "flex"), ("gap", "0.4em"),
                     ("align-items", "center"),
                     ("font-family", "var(--code-font)"),
                     ("font-size", "0.8em")])],
        [Html.splice(m.lo),
         Html.input(
           [Attr.type_("range"), Attr.min("0"), Attr.max("100"),
            Attr.value(string_of_int(m.pct)),
            Attr.on_input(fun s -> Slide(int_of_string(s)))]),
         Html.splice(m.hi),
         Html.text(" = " ++ result)]));
  let expand = Macro(fun m : Model ->
    (quote_( fun lo -> fun hi ->
       lo + (hi - lo) * unquote_( IntLit(m.pct) ) / 100
     ),
     [m.lo, m.hi]));
  let shape = Inline(26)
} in
let baseline = 10 in
let shown = (let u_ = between in (? : u_.Expansion)) in
let cap = (let u_ = between in (? : u_.Expansion)) in
let by_name = (let u_ = between in (? : u_.Expansion)) in
let nested =
  (let u_ = between in (? : u_.Expansion)) in
let computed =
  (let u_ = between in (? : u_.Expansion)) in
(shown, by_name, nested, computed)|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=["shape"],
      "color-fig3",
      {hz|type Color = (r = Int, g = Int, b = Int, a = Int) in
let color : {type Model = (r = SpliceRef, g = SpliceRef, b = SpliceRef, a = SpliceRef); type Action = + ClickOn(Color); type Expansion = Color; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>} =
  {
  type Expansion = Color;
  type Model = (r = SpliceRef, g = SpliceRef, b = SpliceRef, a = SpliceRef);
  type Action = + ClickOn(Color);
  let init =
    let Pure( r ) = new_splice(IntT, Some(IntLit(0))) in
    let Pure( g ) = new_splice(IntT, Some(IntLit(0))) in
    let Pure( b ) = new_splice(IntT, Some(IntLit(0))) in
    let Pure( a ) = new_splice(IntT, Some(IntLit(100))) in
    Pure((r, g, b, a));
  let view = fun model : Model ->
    let Pure( r_res ) = eval_splice(model.r) in
    let Pure( g_res ) = eval_splice(model.g) in
    let Pure( b_res ) = eval_splice(model.b) in
    let Pure( a_res ) = eval_splice(model.a) in
    let cur_color =
      case (r_res, g_res, b_res, a_res)
      | (Some(Val(r)), Some(Val(g)), Some(Val(b)), Some(Val(a))) =>
        Some((r, g, b, a))
      | _ => None
      end
    in
    let size = FixedWidth(20) in
    let Pure( r_editor ) = editor((model.r, size)) in
    let Pure( g_editor ) = editor((model.g, size)) in
    let Pure( b_editor ) = editor((model.b, size)) in
    let Pure( a_editor ) = editor((model.a, size)) in
    let swatch =
      case cur_color
      | Some((r, g, b, a)) =>
        Html.div(
          [Attr.style([
             ("width", "28px"), ("height", "28px"),
             ("border", "1px solid #888"),
             ("background",
              "rgb(" ++ string_of_int(r) ++ " " ++ string_of_int(g) ++ " "
              ++ string_of_int(b) ++ " / " ++ string_of_int(a) ++ "%)")])],
          [])
      | _ =>
        Html.div(
          [Attr.style([("width", "28px"), ("height", "28px"),
                       ("border", "1px solid #888"),
                       ("text-align", "center")])],
          [Html.text("X")])
      end
    in
    let channel = fun (label, ed) ->
      Html.div([Attr.style([("display", "flex"), ("gap", "4px")])],
        [Html.text(label), ed])
    in
    let pick = fun (label, c) ->
      Html.button([Attr.on_click(ClickOn(c))], [Html.text(label)])
    in
    Pure(
      Html.div([Attr.style([("display", "flex"), ("gap", "8px")])],
        [swatch,
         Html.div([],
           [channel(("r", r_editor)), channel(("g", g_editor)),
            channel(("b", b_editor)), channel(("a", a_editor))]),
         Html.div([],
           [pick(("red", (r = 255, g = 0, b = 0, a = 100))),
            pick(("teal", (r = 0, g = 128, b = 128, a = 100))),
            pick(("clear", (r = 0, g = 0, b = 0, a = 0)))])]));
  let update = fun model : Model -> fun a : Action ->
    case a
    | ClickOn(c) =>
      let Pure( _ ) = set_splice((model.r, IntLit(c.r))) in
      let Pure( _ ) = set_splice((model.g, IntLit(c.g))) in
      let Pure( _ ) = set_splice((model.b, IntLit(c.b))) in
      let Pure( _ ) = set_splice((model.a, IntLit(c.a))) in
      Pure(model)
    end;
  let expand =
    Macro(fun model : Model ->
      (quote_( fun r -> fun g -> fun b -> fun a -> (r, g, b, a) ),
       [model.r, model.g, model.b, model.a]));
  let shape = Block(40, 5)
} in
let byte : {type Model = Int; type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>} =
  {
  type Model = Int;
  type Action = Int;
  type Expansion = Int;
  let init = Pure(0);
  let update = fun _m : Model -> fun a : Action -> Pure(a);
  let view = fun m : Model -> Pure(
    Html.div(
      [Attr.style([("display", "flex"), ("gap", "0.5em"),
                   ("align-items", "center"),
                   ("font-family", "var(--code-font)"),
                   ("font-size", "0.8em")])],
      [Html.input([
         Attr.type_("range"), Attr.min("0"), Attr.max("255"),
         Attr.value(string_of_int(m)),
         Attr.on_input(fun s -> int_of_string(s))]),
       Html.text(string_of_int(m))]));
  let expand = Functional(fun m : Model -> m);
  let shape = Inline(20)
} in
let red = (let u_ = byte in case u_.expand | Functional(f_) => f_(255) | Macro(_) => (? : u_.Expansion) end) in
let green = (let u_ = byte in case u_.expand | Functional(f_) => f_(140) | Macro(_) => (? : u_.Expansion) end) in
let blue = (let u_ = byte in case u_.expand | Functional(f_) => f_(0) | Macro(_) => (? : u_.Expansion) end) in
let alpha = (100) in
(let u_ = color in (? : u_.Expansion))|hz},
    ),
    slide(
      ~wrong=[
        "Option: Expected a type, but found a type function of kind Type -> Type; apply it to type arguments, e.g. T(Int)",
      ],
      ~helpers=["insert_at", "len", "list_of", "remove_at", "shape"],
      "splice-row",
      {hz|type Orient = + Row + Column in
let cells : {type Model = (orient = Orient, refs = [SpliceRef]); type Action = + InsertBefore(Int) + InsertAfter(Int) + Delete(Int) + Rotate; type Expansion = [Int]; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let len; let insert_at; let remove_at; let list_of; let shape>>} =
  {
  type Model = (orient = Orient, refs = [SpliceRef]);
  type Action =
    + InsertBefore(Int) + InsertAfter(Int) + Delete(Int) + Rotate;
  type Expansion = [Int];
  let init =
    let Pure( a ) = new_splice(IntT, Some(IntLit(1))) in
    let Pure( b ) = new_splice(IntT, Some(IntLit(2))) in
    let Pure( c ) = new_splice(IntT, Some(IntLit(3))) in
    Pure((orient = Row, refs = [a, b, c]));
  let len : [SpliceRef] -> Int =
    fun xs -> case xs | [] => 0 | _ :: tl => 1 + len(tl) end;
  let insert_at : ([SpliceRef], Int, SpliceRef) -> [SpliceRef] =
    fun (xs, i, r) ->
      if i <= 0 then r :: xs
      else case xs
        | [] => [r]
        | x :: rest => x :: insert_at((rest, i - 1, r))
        end;
  let remove_at : ([SpliceRef], Int) -> [SpliceRef] =
    fun (xs, i) ->
      case xs
      | [] => []
      | x :: rest => if i == 0 then rest else x :: remove_at((rest, i - 1))
      end;
  let update = fun m : Model -> fun a : Action ->
    case a
    | InsertBefore(i) =>
      let Pure( r ) = new_splice(IntT, None) in
      Pure((orient = m.orient, refs = insert_at((m.refs, i, r))))
    | InsertAfter(i) =>
      let Pure( r ) = new_splice(IntT, None) in
      Pure((orient = m.orient, refs = insert_at((m.refs, i + 1, r))))
    | Delete(i) => Pure((orient = m.orient, refs = remove_at((m.refs, i))))
    | Rotate =>
      Pure((orient = (case m.orient | Row => Column | Column => Row end),
            refs = m.refs))
    end;
  let view = fun m : Model ->
    let editors = fun rs ->
      case rs
      | [] => view_return @<[Html.T]>([])
      | r :: rest =>
        let Pure( e ) = editor((r, FixedWidth(6))) in
        let Pure( es ) = editors(rest) in
        Pure(e :: es)
      end
    in
    let values = fun rs ->
      case rs
      | [] => view_return @<[Option]>([])
      | r :: rest =>
        let Pure( v ) = eval_splice(r) in
        let Pure( vs ) = values(rest) in
        Pure(v :: vs)
      end
    in
    let tally =
      fun (vs, s, k) ->
        case vs
        | [] => (s, k)
        | Some(Val(x)) :: rest => tally((rest, s + x, k))
        | _ :: rest => tally((rest, s, k + 1))
        end
    in
    let ctl = fun (label, tip, place, act) ->
      Html.button(
        [Attr.class("ll-hov " ++ place), Attr.create("title", tip),
         Attr.on_click(act)],
        [Html.text(label)])
    in
    let cell = fun (i, ed) ->
      Html.div([Attr.class("ll-cell")],
        [ed,
         ctl(("+", "insert before", "ll-before", InsertBefore(i))),
         ctl(("x", "delete", "ll-del", Delete(i))),
         ctl(("+", "insert after", "ll-after", InsertAfter(i)))])
    in
    let cells = fun (i, eds) ->
      case eds
      | [] => []
      | e :: rest => cell((i, e)) :: cells((i + 1, rest))
      end
    in
    let rot = fun place ->
      Html.button(
        [Attr.class("ll-edge " ++ place), Attr.create("title", "rotate"),
         Attr.on_click(Rotate)],
        [Html.text("rotate")])
    in
    let css =
      string_join(("", [
        ".ll-seq{display:inline-flex;position:relative;padding:0 3.6em}",
        ".ll-col{flex-direction:column;padding:1.2em 0}",
        ".ll-cell{position:relative;border:1px solid #999;",
        "margin-left:-1px;padding:0 3px;min-height:1.2em}",
        ".ll-col .ll-cell{margin-left:0;margin-top:-1px}",
        ".ll-hov,.ll-edge{position:absolute;visibility:hidden;z-index:1;",
        "font-size:0.6em;line-height:1;padding:0 2px}",
        ".ll-cell:hover .ll-hov,.ll-seq:hover>.ll-edge{visibility:visible}",
        ".ll-before{left:-0.6em;top:50%;transform:translateY(-50%)}",
        ".ll-after{right:-0.6em;top:50%;transform:translateY(-50%)}",
        ".ll-del{left:50%;top:0;transform:translate(-50%,-50%)}",
        ".ll-col .ll-before{left:50%;top:-0.6em;transform:translateX(-50%)}",
        ".ll-col .ll-after{left:50%;right:auto;top:auto;bottom:-0.6em;",
        "transform:translateX(-50%)}",
        ".ll-col .ll-del{left:auto;right:0;top:50%;transform:translate(50%,-50%)}",
        ".ll-start{left:0;top:50%;transform:translateY(-50%)}",
        ".ll-end{right:0;top:50%;transform:translateY(-50%)}",
        ".ll-col>.ll-start{left:0;top:0;transform:none}",
        ".ll-col>.ll-end{left:0;top:auto;bottom:0;transform:none}"
      ]))
    in
    let seq_class =
      case m.orient | Row => "ll-seq" | Column => "ll-seq ll-col" end
    in
    let Pure( eds ) = editors(m.refs) in
    let Pure( vs ) = values(m.refs) in
    let (total, empty) = tally((vs, 0, 0)) in
    let summary =
      Html.div(
        [Attr.style([("font-family", "var(--code-font)"),
                     ("font-size", "0.8em")])],
        [Html.text("sum " ++ string_of_int(total)
          ++ (if empty == 0 then ""
              else ", " ++ string_of_int(empty) ++ " empty"))])
    in
    let body =
      case m.refs
      | [] =>
        [Html.button([Attr.on_click(InsertBefore(0))], [Html.text("+ cell")])]
      | _ => cells((0, eds))
      end
    in
    Pure(
      Html.div([], [
        Html.node("style", [], [Html.text(css)]),
        Html.div([Attr.class(seq_class)],
          [rot("ll-start")] @ body @ [rot("ll-end")]),
        summary
      ]));
  let list_of = fun vars : [Exp] ->
    case vars
    | [] => quote_( [] )
    | v :: rest => quote_( unquote_( v ) :: unquote_( list_of(rest) ) )
    end;
  let expand =
    Macro(fun m : Model ->
      let n = len(m.refs) in
      let gen = fun vars : [Exp] -> fun i : Int ->
        if i == n then list_of(vars)
        else Abs(fun v -> gen(vars @ [v])(i + 1))
      in
      (gen([])(0), m.refs));
  let shape = fun m : Model ->
    case m.orient
    | Row => Block(7 * len(m.refs) + 10, 2)
    | Column => Block(12, len(m.refs) + len(m.refs) / 5 + 4)
    end
} in
(let u_ = cells in (? : u_.Expansion))|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=[
        "coords",
        "num",
        "or_own",
        "recolor",
        "recolored",
        "shape",
        "shape_node",
        "shape_nodes",
      ],
      "polygon-viewer",
      {hz|type Point = (Float, Float) in
type Label = + Plain + Anchor(String) in
type Vertex = (at = Point, label = Label) in
type Stroke = (width = Float, color = String) in
type Shape =
  + Polygon((name = String, points = [Vertex], stroke = Stroke, fill = String))
  + Path((name = String, points = [Vertex], stroke = Stroke))
in
type Picture = [Shape] in
let polygon_view : {type Model = (shapes = Picture, stroke = String, fill = String); type Action = + SetStroke(String) + SetFill(String) + Own; type Expansion = Picture; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let or_own; let recolor; let recolored; let num; let coords; let shape_node; let shape_nodes; let shape>>} =
  {
  type Model = (shapes = Picture, stroke = String, fill = String);
  type Action = + SetStroke(String) + SetFill(String) + Own;
  type Expansion = Picture;
  let init = Pure((shapes = [], stroke = "", fill = ""));
  let update = fun m : Model -> fun a : Action -> Pure(
    case a
    | SetStroke(c) => (shapes = m.shapes, stroke = c, fill = m.fill)
    | SetFill(c) => (shapes = m.shapes, stroke = m.stroke, fill = c)
    | Own => (shapes = m.shapes, stroke = "", fill = "")
    end);
  let or_own = fun (global, own) : (String, String) -> if global == "" then own else global;
  let recolor = fun (s, stroke, fill) : (Shape, String, String) ->
    case s
    | Polygon(p) =>
      Polygon((name = p.name, points = p.points,
               stroke = (width = p.stroke.width, color = or_own((stroke, p.stroke.color))),
               fill = or_own((fill, p.fill))))
    | Path(p) =>
      Path((name = p.name, points = p.points,
            stroke = (width = p.stroke.width, color = or_own((stroke, p.stroke.color)))))
    end;
  let recolored : (Picture, String, String) -> Picture =
    fun ss, stroke, fill ->
      case ss | [] => [] | s :: tl => recolor((s, stroke, fill)) :: recolored(tl, stroke, fill) end;
  let num = fun x : Float -> to_fixed(x, 1);
  let coords : [Vertex] -> String =
    fun vs ->
      case vs
      | [] => ""
      | v :: tl =>
        let (x, y) = v.at in
        num(x) ++ "," ++ num(y) ++ (case tl | [] => "" | _ => " " ++ coords(tl) end)
      end;
  let shape_node = fun s : Shape ->
    case s
    | Polygon(p) =>
      Html.node("polygon",
        [Attr.create("points", coords(p.points)), Attr.create("fill", p.fill),
         Attr.create("stroke", p.stroke.color),
         Attr.create("stroke-width", num(p.stroke.width)),
         Attr.create("stroke-linejoin", "round")], [])
    | Path(p) =>
      Html.node("polyline",
        [Attr.create("points", coords(p.points)), Attr.create("fill", "none"),
         Attr.create("stroke", p.stroke.color),
         Attr.create("stroke-width", num(p.stroke.width)),
         Attr.create("stroke-linejoin", "round"),
         Attr.create("stroke-linecap", "round")], [])
    end;
  let shape_nodes : Picture -> [Html.T] =
    fun ss -> case ss | [] => [] | s :: tl => shape_node(s) :: shape_nodes(tl) end;
  let view = fun m : Model -> Pure(
    Html.div([Attr.style([("font-family", "var(--code-font)"), ("font-size", "0.8em")])], [
      Html.node("svg",
        [Attr.create("viewBox", "0 0 320 240"), Attr.width("320"), Attr.height("240"),
         Attr.style([("border", "1px solid #ccc"), ("background", "#fafafa")])],
        shape_nodes(recolored(m.shapes, m.stroke, m.fill))),
      Html.div([Attr.style([("display", "flex"), ("gap", "0.8em"), ("margin-top", "0.4em")])], [
        Html.node("label", [], [Html.text("stroke "),
          Html.input([Attr.type_("color"), Attr.value(or_own((m.stroke, "#333333"))),
                      Attr.on_input(fun v -> SetStroke(v))])]),
        Html.node("label", [], [Html.text("fill "),
          Html.input([Attr.type_("color"), Attr.value(or_own((m.fill, "#f2c94c"))),
                      Attr.on_input(fun v -> SetFill(v))])]),
        Html.button([Attr.on_click(Own)], [Html.text("own colors")])])
    ]));
  let expand = Functional(fun m : Model -> recolored(m.shapes, m.stroke, m.fill));
  let shape = Block(40, 16)
} in
(let u_ = polygon_view in case u_.expand | Functional(f_) => f_((
  shapes = [
    Polygon((
      name = "shirt",
      points = [
        (at = (130., 40.), label = Plain),
        (at = (160., 60.), label = Anchor("neck")),
        (at = (190., 40.), label = Plain),
        (at = (232., 56.), label = Plain),
        (at = (272., 112.), label = Anchor("right hand")),
        (at = (240., 128.), label = Plain),
        (at = (224., 104.), label = Plain),
        (at = (222., 206.), label = Anchor("right hip")),
        (at = (98., 206.), label = Anchor("left hip")),
        (at = (96., 104.), label = Plain),
        (at = (80., 128.), label = Plain),
        (at = (48., 112.), label = Anchor("left hand")),
        (at = (88., 56.), label = Plain)
      ],
      stroke = (width = 3., color = "#2b4a6f"),
      fill = "#5b8bd0")),
    Path((
      name = "stitching",
      points = [
        (at = (104., 194.), label = Plain),
        (at = (216., 194.), label = Plain)
      ],
      stroke = (width = 1., color = "#dce8f7")))
  ],
  stroke = "", fill = "")) | Macro(_) => (? : u_.Expansion) end)|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=[
        "aura_nodes",
        "auras",
        "clamp",
        "clamp100",
        "dist",
        "eye",
        "moods",
        "names",
        "names_code",
        "pieces",
        "ring",
        "rows_code",
        "shape",
        "skins",
        "stamp_node",
        "stamp_nodes",
        "third",
      ],
      "nineties-face",
      {hz|let slider : (? -> {type Model = Int; type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>}) =
  fun (label, lo, hi) : (String, Int, Int) -> {
  type Model = Int;
  type Action = Int;
  type Expansion = Int;
  let init = Pure(lo);
  let update = fun _m : Model -> fun a : Action -> Pure(a);
  let view = fun m : Model -> Pure(
    Html.div(
      [Attr.style([("display", "flex"), ("gap", "0.5em"),
                   ("align-items", "center"),
                   ("font-family", "var(--code-font)"),
                   ("font-size", "0.8em")])],
      [Html.span([Attr.style([("white-space", "nowrap")])], [Html.text(label)]),
       Html.input([
         Attr.type_("range"), Attr.style([("flex", "1"), ("min-width", "0")]),
         Attr.min(string_of_int(lo)), Attr.max(string_of_int(hi)),
         Attr.value(string_of_int(m)),
         Attr.on_input(fun s -> int_of_string(s))
       ]),
       Html.span([Attr.style([("white-space", "nowrap"), ("min-width", "3ch")])], [Html.text(string_of_int(m))])]));
  let expand = Functional(fun m : Model -> m);
  let shape = Inline(30)
} in
let stamp_dial = slider("stamp", 0, 13) in
let love_dial = slider("fear / love", 0, 100) in
let dread_dial = slider("whimsy / horror", 0, 100) in
let smiley : {type Model = (stamp = SpliceRef, love = SpliceRef, dread = SpliceRef); type Action = (); type Expansion = String; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let names; let pieces; let clamp; let clamp100; let third; let dist; let moods; let auras; let skins; let ring; let stamp_node; let stamp_nodes; let aura_nodes; let eye; let names_code; let rows_code; let shape>>} =
  {
  type Model = (stamp = SpliceRef, love = SpliceRef, dread = SpliceRef);
  type Action = ();
  type Expansion = String;
  let init =
    let Pure( s ) = new_splice((IntT, Some(IntLit(0)))) in
    let Pure( l ) = new_splice((IntT, Some(IntLit(50)))) in
    let Pure( h ) = new_splice((IntT, Some(IntLit(50)))) in
    Pure((stamp = s, love = l, dread = h));
  let update = fun m : Model -> fun _a : Action -> Pure(m);
  let names =
    ["nice", "sunny", "rainy", "incognito", "profitable", "submerged",
     "magnified", "airheaded", "secure", "sleepy", "prized",
     "bird watching", "peaceful", "evil clown"];
  let pieces = fun s : Int ->
    if s == 1 then [("☀️", 168, 20, 50)]
    else if s == 2 then [("☂️", 100, 0, 90)]
    else if s == 3 then [("🕶️", 100, 98, 80)]
    else if s == 4 then [("💲", 68, 104, 40), ("💲", 132, 104, 40)]
    else if s == 5 then [("🤿", 100, 100, 95)]
    else if s == 6 then [("🔍", 140, 104, 70)]
    else if s == 7 then [("🎈", 100, -10, 70)]
    else if s == 8 then [("🔒", 100, 30, 60)]
    else if s == 9 then [("💤", 168, 40, 45)]
    else if s == 10 then [("🎀", 100, 26, 55)]
    else if s == 11 then [("🐦", 72, 28, 45)]
    else if s == 12 then [("☮️", 100, 160, 36)]
    else if s == 13 then [("🔴", 100, 128, 26)]
    else [];
  let clamp = fun n : Int -> if n < 0 then 0 else if n > 13 then 13 else n;
  let clamp100 = fun n : Int -> if n < 0 then 0 else if n > 100 then 100 else n;
  let third = fun n : Int -> if n < 34 then 0 else if n < 67 then 1 else 2;
  let dist = fun n : Int -> if n < 50 then 50 - n else n - 50;
  let moods =
    [["spooked, ", "silly, ", "smitten, "],
     ["nervous, ", "", "cozy, "],
     ["terrified, ", "haunted, ", "lovesick, "]];
  let auras =
    [[("👻", "🎃"), ("🎉", "🤪"), ("💕", "🦄")],
     [("💦", "😰"), ("✨", "✨"), ("💛", "☕")],
     [("💀", "🕷️"), ("🦇", "🕸️"), ("🧟", "💘")]];
  let skins = ["gold", "#f2c94c", "#a8c69f"];
  let ring =
    [(190, 110), (173, 163), (128, 196), (72, 196), (27, 163),
     (10, 110), (27, 57), (72, 24), (128, 24), (173, 57)];
  let stamp_node = fun (glyph, x, y, size) : (String, Int, Int, Int) ->
    Html.node("text",
      [Attr.create("x", string_of_int(x)), Attr.create("y", string_of_int(y)),
       Attr.create("font-size", string_of_int(size)),
       Attr.create("text-anchor", "middle"),
       Attr.create("dominant-baseline", "middle")],
      [Html.text(glyph)]);
  let stamp_nodes = fun ps ->
    case ps
    | [] => []
    | p :: rest => stamp_node(p) :: stamp_nodes(rest)
    end;
  let aura_nodes = fun (i, places, pair, shown) ->
    case places
    | [] => []
    | (x, y) :: rest =>
      let (a, b) = pair in
      Html.node("text",
        [Attr.create("x", string_of_int(x)), Attr.create("y", string_of_int(y)),
         Attr.create("font-size", "26"),
         Attr.create("text-anchor", "middle"),
         Attr.create("dominant-baseline", "middle"),
         Attr.create("opacity", if i < shown then "1" else "0")],
        [Html.text(if i - (i / 2) * 2 == 0 then a else b)])
      :: aura_nodes((i + 1, rest, pair, shown))
    end;
  let eye = fun (x, col, fear) : (Int, Int, Int) ->
    if col == 2 then stamp_node(("❤️", x, 95, 34))
    else
      Html.node("ellipse",
        [Attr.create("cx", string_of_int(x)), Attr.create("cy", "95"),
         Attr.create("rx", string_of_int(7 + fear / 8)),
         Attr.create("ry", string_of_int(12 + fear / 5))], []);
  let view = fun m : Model ->
    let Pure( s_res ) = eval_splice(m.stamp) in
    let Pure( l_res ) = eval_splice(m.love) in
    let Pure( h_res ) = eval_splice(m.dread) in
    let s = case s_res | Some(Val(n)) => clamp(n) | _ => 0 end in
    let l = case l_res | Some(Val(n)) => clamp100(n) | _ => 50 end in
    let h = case h_res | Some(Val(n)) => clamp100(n) | _ => 50 end in
    let row = third(h) in
    let col = third(l) in
    let fear = if l < 50 then 50 - l else 0 in
    let shown = (dist(l) + dist(h)) / 10 in
    let smile_y = 110 + l * 62 / 100 in
    Pure(
      Html.node("svg",
        [Attr.create("viewBox", "0 -40 200 290"),
         Attr.width("200"), Attr.height("290")],
        [Html.node("circle",
           [Attr.create("cx", "100"), Attr.create("cy", "110"),
            Attr.create("r", "80"), Attr.create("fill", nth((skins, row))),
            Attr.create("stroke", "black"), Attr.create("stroke-width", "3")],
           []),
         eye((72, col, fear)), eye((128, col, fear)),
         Html.node("path",
           [Attr.create("d",
              "M58 132 Q100 " ++ string_of_int(smile_y) ++ " 142 132"),
            Attr.create("stroke", if row == 2 then "darkred" else "black"),
            Attr.create("fill", "none"),
            Attr.create("stroke-width", "5"),
            Attr.create("stroke-linecap", "round")], [])]
        @ stamp_nodes(pieces(s))
        @ aura_nodes((0, ring, nth((nth((auras, row)), col)), shown))
        @ [Html.node("text",
             [Attr.create("x", "100"), Attr.create("y", "232"),
              Attr.create("text-anchor", "middle"),
              Attr.create("font-size", "18"),
              Attr.create("font-family", "var(--code-font)")],
             [Html.text("Have a " ++ nth((nth((moods, row)), col))
                        ++ nth((names, s)) ++ " day")])]));
  let names_code = fun ns ->
    case ns
    | [] => quote_( [] )
    | n :: rest => quote_( unquote_( StringLit(n) ) :: unquote_( names_code(rest) ) )
    end;
  let rows_code = fun rs ->
    case rs
    | [] => quote_( [] )
    | r :: rest => quote_( unquote_( names_code(r) ) :: unquote_( rows_code(rest) ) )
    end;
  let expand = Macro(fun m : Model ->
    (quote_( fun s -> fun l -> fun h ->
       "Have a "
       ++ nth((nth((unquote_( rows_code(moods) ),
                    if h < 34 then 0 else if h < 67 then 1 else 2)),
               if l < 34 then 0 else if l < 67 then 1 else 2))
       ++ nth((unquote_( names_code(names) ),
               if s < 0 then 0 else if s > 13 then 13 else s))
       ++ " day"
     ),
     [m.stamp, m.love, m.dread]));
  let shape = Block(26, 15)
} in
let stamp = (let u_ = stamp_dial in case u_.expand | Functional(f_) => f_(4) | Macro(_) => (? : u_.Expansion) end) in
let love = (let u_ = love_dial in case u_.expand | Functional(f_) => f_(50) | Macro(_) => (? : u_.Expansion) end) in
let dread = (let u_ = dread_dial in case u_.expand | Functional(f_) => f_(50) | Macro(_) => (? : u_.Expansion) end) in
let (day) = (let u_ = smiley in (? : u_.Expansion)) in
day|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=[
        "bounds",
        "button",
        "control",
        "coords",
        "count",
        "drop_shape",
        "edit",
        "framing",
        "grow",
        "grow_all",
        "handle",
        "handles",
        "len",
        "name_of",
        "near",
        "num",
        "points_of",
        "rebuild",
        "set_shape",
        "set_vertex",
        "shape",
        "shape_at",
        "shape_node",
        "shape_nodes",
        "stroke_of",
        "toggled",
        "vertex_at",
        "vertices_of",
        "view_box",
        "with_name",
        "with_points",
        "with_stroke",
      ],
      "arms",
      {hz|type Point = (Float, Float) in
type Label = + Plain + Anchor(String) in
type Vertex = (at = Point, label = Label) in
type Stroke = (width = Float, color = String) in
type Shape =
  + Polygon((name = String, points = [Vertex], stroke = Stroke, fill = String))
  + Path((name = String, points = [Vertex], stroke = Stroke))
in
type Picture = [Shape] in
type Found = + Found(Point) + Missing in
type Style = + TShirt + LongSleeves + TankTop in
module Drawing = {
  let polygons : {type Model = (shapes = Picture, current = Int, chosen = Int, held = Bool, moved = Bool); type Action = + Down(Int, Int) + MoveTo(Int, Int) + Up
      + NewPolygon + NewPath + Toggle + Remove + Next + Prev
      + SetName(String) + SetWidth(String) + SetStroke(String) + SetFill(String)
      + SetAnchor(String); type Expansion = Picture; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let len; let count; let shape_at; let set_shape; let drop_shape; let vertex_at; let set_vertex; let points_of; let with_points; let name_of; let stroke_of; let with_stroke; let with_name; let toggled; let near; let rebuild; let edit; let num; let coords; let shape_node; let shape_nodes; let handle; let handles; let control; let button; let shape>>} =
  {
    type Model =
      (shapes = Picture, current = Int, chosen = Int, held = Bool, moved = Bool);
    type Action =
      + Down(Int, Int) + MoveTo(Int, Int) + Up
      + NewPolygon + NewPath + Toggle + Remove + Next + Prev
      + SetName(String) + SetWidth(String) + SetStroke(String) + SetFill(String)
      + SetAnchor(String);
    type Expansion = Picture;
    let init = Pure((shapes = [], current = -1, chosen = -1, held = false, moved = false));
    let len : [Shape] -> Int =
      fun xs -> case xs | [] => 0 | _ :: tl => 1 + len(tl) end;
    let count : [Vertex] -> Int =
      fun xs -> case xs | [] => 0 | _ :: tl => 1 + count(tl) end;
    let shape_at : (Picture, Int) -> Shape =
      fun xs, i ->
        case xs
        | [] => Path((name = "", points = [], stroke = (width = 1., color = "black")))
        | hd :: tl => if i <= 0 then hd else shape_at(tl, i - 1)
        end;
    let set_shape : (Picture, Int, Shape) -> Picture =
      fun xs, i, s ->
        case xs
        | [] => []
        | hd :: tl => if i <= 0 then s :: tl else hd :: set_shape(tl, i - 1, s)
        end;
    let drop_shape : (Picture, Int) -> Picture =
      fun xs, i ->
        case xs
        | [] => []
        | hd :: tl => if i <= 0 then tl else hd :: drop_shape(tl, i - 1)
        end;
    let vertex_at : ([Vertex], Int) -> Vertex =
      fun xs, i ->
        case xs
        | [] => (at = (0., 0.), label = Plain)
        | hd :: tl => if i <= 0 then hd else vertex_at(tl, i - 1)
        end;
    let set_vertex : ([Vertex], Int, Vertex) -> [Vertex] =
      fun xs, i, v ->
        case xs
        | [] => []
        | hd :: tl => if i <= 0 then v :: tl else hd :: set_vertex(tl, i - 1, v)
        end;
    let points_of : Shape -> [Vertex] =
      fun s -> case s | Polygon(p) => p.points | Path(p) => p.points end;
    let with_points : (Shape, [Vertex]) -> Shape =
      fun s, vs ->
        case s
        | Polygon(p) => Polygon((name = p.name, points = vs, stroke = p.stroke, fill = p.fill))
        | Path(p) => Path((name = p.name, points = vs, stroke = p.stroke))
        end;
    let name_of : Shape -> String =
      fun s -> case s | Polygon(p) => p.name | Path(p) => p.name end;
    let stroke_of : Shape -> Stroke =
      fun s -> case s | Polygon(p) => p.stroke | Path(p) => p.stroke end;
    let with_stroke : (Shape, Stroke) -> Shape =
      fun s, k ->
        case s
        | Polygon(p) => Polygon((name = p.name, points = p.points, stroke = k, fill = p.fill))
        | Path(p) => Path((name = p.name, points = p.points, stroke = k))
        end;
    let with_name : (Shape, String) -> Shape =
      fun s, n ->
        case s
        | Polygon(p) => Polygon((name = n, points = p.points, stroke = p.stroke, fill = p.fill))
        | Path(p) => Path((name = n, points = p.points, stroke = p.stroke))
        end;
    let toggled : Shape -> Shape =
      fun s ->
        case s
        | Polygon(p) => Path((name = p.name, points = p.points, stroke = p.stroke))
        | Path(p) => Polygon((name = p.name, points = p.points, stroke = p.stroke, fill = "#ffffff"))
        end;
    let near : ([Vertex], Float, Float, Int) -> Int =
      fun vs, x, y, i ->
        case vs
        | [] => -1
        | v :: tl =>
          let (vx, vy) = v.at in
          let dx = vx -. x in
          let dy = vy -. y in
          if dx *. dx +. dy *. dy <=. 64. then i else near(tl, x, y, i + 1)
        end;
    let rebuild = fun (_m, shapes, current, chosen, held, moved) :
        (Model, Picture, Int, Int, Bool, Bool) ->
      (shapes = shapes, current = current, chosen = chosen, held = held, moved = moved);
    let edit = fun (m, f) : (Model, Shape -> Shape) ->
      if m.current < 0 then m
      else rebuild((m, set_shape(m.shapes, m.current, f(shape_at(m.shapes, m.current))),
               m.current, m.chosen, m.held, m.moved));
    let update = fun m : Model -> fun a : Action -> Pure(
      case a
      | Down(px, py) =>
        let x = float_of_int(px) in
        let y = float_of_int(py) in
        if m.current < 0 then
          rebuild((m, m.shapes @ [Polygon((name = "shape", points = [(at = (x, y), label = Plain)],
                                      stroke = (width = 2., color = "#333333"), fill = "#f2c94c"))],
              len(m.shapes), 0, true, false))
        else
          let vs = points_of(shape_at(m.shapes, m.current)) in
          let hit = near(vs, x, y, 0) in
          if hit == -1 then
            let added = with_points(shape_at(m.shapes, m.current), vs @ [(at = (x, y), label = Plain)]) in
            rebuild((m, set_shape(m.shapes, m.current, added), m.current, count(vs), true, true))
          else rebuild((m, m.shapes, m.current, hit, true, false))
      | MoveTo(px, py) =>
        if !m.held || m.chosen < 0 then m
        else
          let s = shape_at(m.shapes, m.current) in
          let vs = points_of(s) in
          let v = vertex_at(vs, m.chosen) in
          let moved = with_points(s, set_vertex(vs, m.chosen,
            (at = (float_of_int(px), float_of_int(py)), label = v.label))) in
          rebuild((m, set_shape(m.shapes, m.current, moved), m.current, m.chosen, true, true))
      | Up => rebuild((m, m.shapes, m.current, m.chosen, false, false))
      | NewPolygon =>
        rebuild((m, m.shapes @ [Polygon((name = "polygon", points = [], stroke = (width = 2., color = "#333333"), fill = "#9ecae1"))],
            len(m.shapes), -1, false, false))
      | NewPath =>
        rebuild((m, m.shapes @ [Path((name = "path", points = [], stroke = (width = 2., color = "#333333")))],
            len(m.shapes), -1, false, false))
      | Toggle => edit((m, toggled))
      | Remove =>
        if m.current < 0 then m
        else rebuild((m, drop_shape(m.shapes, m.current), m.current - 1, -1, false, false))
      | Next =>
        if len(m.shapes) == 0 then m
        else rebuild((m, m.shapes, if m.current + 1 >= len(m.shapes) then 0 else m.current + 1, -1, false, false))
      | Prev =>
        if len(m.shapes) == 0 then m
        else rebuild((m, m.shapes, if m.current <= 0 then len(m.shapes) - 1 else m.current - 1, -1, false, false))
      | SetName(n) => edit((m, fun s -> with_name(s, n)))
      | SetWidth(w) =>
        edit((m, fun s -> with_stroke(s, (width = float_of_int(int_of_string(w)), color = stroke_of(s).color))))
      | SetStroke(c) =>
        edit((m, fun s -> with_stroke(s, (width = stroke_of(s).width, color = c))))
      | SetFill(c) =>
        edit((m, fun s ->
          case s
          | Polygon(p) => Polygon((name = p.name, points = p.points, stroke = p.stroke, fill = c))
          | Path(_) => s
          end))
      | SetAnchor(n) =>
        if m.chosen < 0 then m
        else edit((m, fun s ->
          let vs = points_of(s) in
          let v = vertex_at(vs, m.chosen) in
          with_points(s, set_vertex(vs, m.chosen,
            (at = v.at, label = if n == "" then Plain else Anchor(n))))))
      end);
    let num = fun x : Float -> to_fixed(x, 1);
    let coords : [Vertex] -> String =
      fun vs ->
        case vs
        | [] => ""
        | v :: tl =>
          let (x, y) = v.at in
          to_fixed(x, 1) ++ "," ++ to_fixed(y, 1) ++ " " ++ coords(tl)
        end;
    let shape_node = fun s : Shape ->
      case s
      | Polygon(p) =>
        Html.node("polygon",
          [Attr.create("points", coords(p.points)), Attr.create("fill", p.fill),
           Attr.create("stroke", p.stroke.color),
           Attr.create("stroke-width", num(p.stroke.width)),
           Attr.create("stroke-linejoin", "round")], [])
      | Path(p) =>
        Html.node("polyline",
          [Attr.create("points", coords(p.points)), Attr.create("fill", "none"),
           Attr.create("stroke", p.stroke.color),
           Attr.create("stroke-width", num(p.stroke.width)),
           Attr.create("stroke-linejoin", "round"),
           Attr.create("stroke-linecap", "round")], [])
      end;
    let shape_nodes : Picture -> [Html.T] =
      fun ss -> case ss | [] => [] | s :: tl => shape_node(s) :: shape_nodes(tl) end;
    let handle = fun (v, i, chosen) : (Vertex, Int, Int) ->
      let (x, y) = v.at in
      let fill = if i == chosen then "coral" else "teal" in
      case v.label
      | Plain =>
        [Html.node("circle",
           [Attr.create("cx", num(x)), Attr.create("cy", num(y)),
            Attr.create("r", "5"), Attr.create("fill", fill)], [])]
      | Anchor(n) =>
        [Html.node("rect",
           [Attr.create("x", num(x -. 5.)), Attr.create("y", num(y -. 5.)),
            Attr.create("width", "10"), Attr.create("height", "10"),
            Attr.create("fill", fill),
            Attr.create("transform", "rotate(45 " ++ num(x) ++ " " ++ num(y) ++ ")")], []),
         Html.node("text",
           [Attr.create("x", num(x +. 9.)), Attr.create("y", num(y -. 7.)),
            Attr.create("font-size", "11"),
            Attr.create("font-family", "var(--code-font)")],
           [Html.text(n)])]
      end;
    let handles : ([Vertex], Int, Int) -> [Html.T] =
      fun vs, i, chosen ->
        case vs | [] => [] | v :: tl => handle((v, i, chosen)) @ handles(tl, i + 1, chosen) end;
    let control = fun (label, input) : (String, Html.T) ->
      Html.node("label", [Attr.style([("display", "flex"), ("gap", "0.4em"), ("align-items", "center")])],
        [Html.text(label), input]);
    let button = fun (label, a) : (String, Action) ->
      Html.button([Attr.on_click(a)], [Html.text(label)]);
    let view = fun m : Model -> Pure(
      let s = shape_at(m.shapes, m.current) in
      let editing = m.current >= 0 in
      let chosen_label =
        if m.chosen < 0 then ""
        else case vertex_at(points_of(s), m.chosen).label | Plain => "" | Anchor(n) => n end in
      Html.div([Attr.style([("font-family", "var(--code-font)"), ("font-size", "0.8em")])], [
        Html.node("svg",
          [Attr.create("viewBox", "0 0 320 240"), Attr.width("320"), Attr.height("240"),
           Attr.style([("border", "1px solid #ccc"), ("background", "#fafafa")]),
           Attr.on_mouse_down_at(fun (x, y) -> Down(x, y)),
           Attr.on_mouse_move_at(fun (x, y) -> MoveTo(x, y)),
           Attr.on_mouse_up_at(fun _ -> Up)],
          shape_nodes(m.shapes) @ (if editing then handles(points_of(s), 0, m.chosen) else [])),
        Html.div([Attr.style([("display", "flex"), ("flex-wrap", "wrap"), ("gap", "0.4em"), ("margin", "0.4em 0")])],
          [button(("new polygon", NewPolygon)), button(("new path", NewPath)),
           button(("< shape", Prev)), button(("shape >", Next))]
          @ (if editing then
               [button((case s | Polygon(_) => "open it" | Path(_) => "close it" end, Toggle)),
                button(("remove", Remove))]
             else [])),
        Html.div([Attr.style([("display", "flex"), ("flex-wrap", "wrap"), ("gap", "0.8em")])],
          if !editing then [Html.text("no shape yet: click the drawing")]
          else
            [control(("name", Html.input([Attr.value(name_of(s)), Attr.on_input(fun v -> SetName(v))]))),
             control(("width", Html.input([Attr.type_("range"), Attr.min("1"), Attr.max("12"),
                       Attr.value(to_fixed(stroke_of(s).width, 0)),
                       Attr.on_input(fun v -> SetWidth(v))]))),
             control(("stroke", Html.input([Attr.type_("color"), Attr.value(stroke_of(s).color),
                       Attr.on_input(fun v -> SetStroke(v))])))]
            @ (case s
               | Polygon(p) =>
                 [control(("fill", Html.input([Attr.type_("color"), Attr.value(p.fill),
                            Attr.on_input(fun v -> SetFill(v))])))]
               | Path(_) => []
               end)
            @ (if m.chosen < 0 then []
               else [control(("anchor", Html.input([Attr.value(chosen_label),
                        Attr.placeholder("name this point"),
                        Attr.on_input(fun v -> SetAnchor(v))])))])),
        Html.div([Attr.style([("margin-top", "0.4em"), ("opacity", "0.7")])],
          [Html.text(string_of_int(len(m.shapes)) ++ " shapes"
            ++ (if editing then ", editing " ++ name_of(s) ++ " (" ++ string_of_int(count(points_of(s))) ++ " points)" else ""))])
      ]));
    let expand = Functional(fun m : Model -> m.shapes);
    let shape = Block(46, 20)
  };
  let picture : {type Model = (picture = SpliceRef); type Action = (); type Expansion = Picture; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let num; let coords; let shape_node; let shape_nodes; let vertices_of; let grow; let grow_all; let bounds; let framing; let view_box; let shape>>} =
  {
    type Model = (picture = SpliceRef);
    type Action = ();
    type Expansion = Picture;
    let init = let Pure( p ) = new_splice((AnyT, None)) in Pure((picture = p));
    let update = fun m : Model -> fun _a : Action -> Pure(m);
    let num = fun x : Float -> to_fixed(x, 1);
    let coords : [Vertex] -> String =
      fun vs ->
        case vs
        | [] => ""
        | v :: tl =>
          let (x, y) = v.at in
          to_fixed(x, 1) ++ "," ++ to_fixed(y, 1) ++ " " ++ coords(tl)
        end;
    let shape_node = fun s : Shape ->
      case s
      | Polygon(p) =>
        Html.node("polygon",
          [Attr.create("points", coords(p.points)), Attr.create("fill", p.fill),
           Attr.create("stroke", p.stroke.color),
           Attr.create("stroke-width", num(p.stroke.width)),
           Attr.create("stroke-linejoin", "round")], [])
      | Path(p) =>
        Html.node("polyline",
          [Attr.create("points", coords(p.points)), Attr.create("fill", "none"),
           Attr.create("stroke", p.stroke.color),
           Attr.create("stroke-width", num(p.stroke.width)),
           Attr.create("stroke-linejoin", "round"),
           Attr.create("stroke-linecap", "round")], [])
      end;
    let shape_nodes : Picture -> [Html.T] =
      fun ss -> case ss | [] => [] | s :: tl => shape_node(s) :: shape_nodes(tl) end;
    let vertices_of = fun s : Shape ->
      case s | Polygon(p) => p.points | Path(p) => p.points end;
    let grow = fun ((x0, y0, x1, y1), v) : ((Float, Float, Float, Float), Vertex) ->
      let (x, y) = v.at in
      ((if x -. 12. <. x0 then x -. 12. else x0),
       (if y -. 12. <. y0 then y -. 12. else y0),
       (if x +. 12. >. x1 then x +. 12. else x1),
       (if y +. 12. >. y1 then y +. 12. else y1));
    let grow_all : ((Float, Float, Float, Float), [Vertex]) -> (Float, Float, Float, Float) =
      fun (b, vs) -> case vs | [] => b | v :: tl => grow_all((grow((b, v)), tl)) end;
    let bounds : ((Float, Float, Float, Float), Picture) -> (Float, Float, Float, Float) =
      fun (b, ss) ->
        case ss | [] => b | s :: tl => bounds((grow_all((b, vertices_of(s))), tl)) end;
    let framing : Picture -> Picture =
      fun ss ->
        case ss
        | [] => []
        | s :: tl =>
          case s
          | Path(p) => if p.name == "frame" then [s] else framing(tl)
          | _ => framing(tl)
          end
        end;
    let view_box = fun pic : Picture ->
      let boxed = case framing(pic) | [] => pic | f => f end in
      let start =
        case boxed
        | [] => (0., 0., 0., 0.)
        | s :: _ =>
          case vertices_of(s)
          | [] => (0., 0., 0., 0.)
          | v :: _ => let (x, y) = v.at in (x, y, x, y)
          end
        end in
      let (x0, y0, x1, y1) = bounds((start, boxed)) in
      let (w, h) = (x1 -. x0, y1 -. y0) in
      let (w2, h2) =
        if w *. 440. >. h *. 320. then (w, w *. 440. /. 320.) else (h *. 320. /. 440., h) in
      num(x0 -. (w2 -. w) /. 2.) ++ " " ++ num(y0 -. (h2 -. h) /. 2.) ++ " "
      ++ num(w2) ++ " " ++ num(h2);
    let view = fun m : Model ->
      let Pure( r ) = eval_splice(m.picture) in
      Pure(
        case r
        | Some(Val(pic)) =>
          Html.node("svg",
            [Attr.create("viewBox", view_box(pic)), Attr.width("320"),
             Attr.height("440"),
             Attr.style([("border", "1px solid #ccc"), ("background", "#fafafa")])],
            shape_nodes(pic))
        | _ =>
          Html.div([Attr.style([("font-family", "var(--code-font)"), ("font-size", "0.8em")])],
            [Html.text("no picture yet")])
        end);
    let expand = Macro(fun m : Model -> (quote_( fun p -> p ), [m.picture]));
    let shape = Block(34, 22)
  };
  let points_of : Shape -> [Vertex] =
    fun s -> case s | Polygon(p) => p.points | Path(p) => p.points end;
  let with_points : (Shape, [Vertex]) -> Shape =
    fun s, vs ->
      case s
      | Polygon(p) => Polygon((name = p.name, points = vs, stroke = p.stroke, fill = p.fill))
      | Path(p) => Path((name = p.name, points = vs, stroke = p.stroke))
      end;
  let anchor_in : ([Vertex], String) -> Found =
    fun vs, n ->
      case vs
      | [] => Missing
      | v :: tl =>
        case v.label
        | Anchor(a) => if a == n then Found(v.at) else anchor_in(tl, n)
        | Plain => anchor_in(tl, n)
        end
      end;
  let anchor : (Picture, String) -> Found =
    fun pic, n ->
      case pic
      | [] => Missing
      | s :: tl =>
        case anchor_in(points_of(s), n) | Found(p) => Found(p) | Missing => anchor(tl, n) end
      end;
  let shift_points : ([Vertex], Float, Float) -> [Vertex] =
    fun vs, dx, dy ->
      case vs
      | [] => []
      | v :: tl =>
        let (x, y) = v.at in
        (at = (x +. dx, y +. dy), label = v.label) :: shift_points(tl, dx, dy)
      end;
  let shift : (Picture, Float, Float) -> Picture =
    fun pic, dx, dy ->
      case pic
      | [] => []
      | s :: tl => with_points(s, shift_points(points_of(s), dx, dy)) :: shift(tl, dx, dy)
      end;
  let under : (Picture, String, Picture, String) -> Picture =
    fun piece, a, base, b ->
      case (anchor(piece, a), anchor(base, b))
      | (Found((px, py)), Found((bx, by))) => shift(piece, bx -. px, by -. py) @ base
      | _ => piece @ base
      end;
  let choice : (poly A -> (? -> {type Model = A; type Action = A; type Expansion = A; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let button; let shape>>})) =
  typfun A -> fun cases : [(String, A)] -> {
    type Model = A;
    type Action = A;
    type Expansion = A;
    let init = let (_, v) = head(cases) in Pure(v);
    let update = fun _m : Model -> fun a : Action -> Pure(a);
    let button = fun (label, v, pressed) : (String, A, Bool) ->
      Html.button(
        [Attr.class("choice-button"), Attr.disabled(pressed),
         Attr.on_click(v)],
        [Html.text(label)]);
    let view = fun m : Model -> Pure(
      Html.div(
        [Attr.class("choice")],
        map((cases, fun (label, v) : (String, A) ->
          button((label, v, v == m))))));
    let expand = Functional(fun m : Model -> m);
    let shape =
      let rows = fun (cs, col, n) : ([(String, A)], Int, Int) ->
        case cs
        | [] => n
        | (label, _) :: tl =>
          let w = (3 * string_length(label) + 8) / 4 in
          if col + w > 36 then rows((tl, w, n + 1))
          else rows((tl, col + w, n))
        end in
      Block(36, rows((cases, 0, 1)))
  };
  let slider : (? -> {type Model = Int; type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>}) =
  fun (label, lo, hi) : (String, Int, Int) -> {
    type Model = Int;
    type Action = Int;
    type Expansion = Int;
    let init = Pure((lo + hi) / 2);
    let update = fun _m : Model -> fun a : Action -> Pure(a);
    let view = fun m : Model -> Pure(
      Html.div(
        [Attr.style([("display", "flex"), ("gap", "0.5em"), ("align-items", "center"),
                     ("font-family", "var(--code-font)"), ("font-size", "0.8em")])],
        [Html.span([Attr.style([("white-space", "nowrap")])], [Html.text(label)]),
         Html.input([
           Attr.type_("range"),
           Attr.min(string_of_int(lo)), Attr.max(string_of_int(hi)),
           Attr.value(string_of_int(m)),
           Attr.style([("flex", "1"), ("min-width", "0")]),
           Attr.on_input(fun s -> int_of_string(s))]),
         Html.span([Attr.style([("white-space", "nowrap"), ("min-width", "3ch")])],
           [Html.text(string_of_int(m))])]));
    let expand = Functional(fun m : Model -> m);
    let shape = Inline(34)
  };
  let placed : (Picture, String, Picture, String) -> Picture =
    fun piece, a, base, b ->
      case (anchor(piece, a), anchor(base, b))
      | (Found((px, py)), Found((bx, by))) => shift(piece, bx -. px, by -. py)
      | _ => piece
      end;
  let mirror_points : [Vertex] -> [Vertex] =
    fun vs ->
      case vs
      | [] => []
      | v :: tl =>
        let (x, y) = v.at in
        (at = (0. -. x, y), label = v.label) :: mirror_points(tl)
      end;
  let mirrored : Picture -> Picture =
    fun pic ->
      case pic
      | [] => []
      | s :: tl => with_points(s, mirror_points(points_of(s))) :: mirrored(tl)
      end;
  let named : (Picture, String) -> Picture =
    fun pic, n ->
      case pic
      | [] => []
      | s :: tl =>
        let name = case s | Polygon(p) => p.name | Path(p) => p.name end in
        if name == n then s :: named(tl, n) else named(tl, n)
      end;
  let frame = fun (x0, y0, x1, y1) : (Float, Float, Float, Float) ->
    [Path((name = "frame",
           points = [(at = (x0, y0), label = Plain), (at = (x1, y1), label = Plain)],
           stroke = (width = 0., color = "none")))]
} in
let fmin = fun (x, y) : (Float, Float) -> if x <. y then x else y in
let fmax = fun (x, y) : (Float, Float) -> if x >. y then x else y in
let fabs = fun x : Float -> if x <. 0. then 0. -. x else x in
let stretch_points : ([Vertex], Float, Float, Float, Float) -> [Vertex] =
  fun (vs, cx, cy, sx, sy) ->
    case vs
    | [] => []
    | v :: tl =>
      let (x, y) = v.at in
      (at = (cx +. (x -. cx) *. sx, if y >. cy then cy +. (y -. cy) *. sy else y),
       label = v.label)
      :: stretch_points((tl, cx, cy, sx, sy))
    end in
let stretch : (Picture, Float, Float, Float, Float) -> Picture =
  fun (pic, cx, cy, sx, sy) ->
    case pic
    | [] => []
    | sh :: tl =>
      Drawing.with_points(sh, stretch_points((Drawing.points_of(sh), cx, cy, sx, sy)))
      :: stretch((tl, cx, cy, sx, sy))
    end in
let shirts = (let u_ = Drawing.polygons in case u_.expand | Functional(f_) => f_((
  shapes = [
    Polygon((
      name = "shirt",
      points = [
        (at = (130., 40.), label = Plain),
        (at = (160., 60.), label = Anchor("neck")),
        (at = (190., 40.), label = Plain),
        (at = (226., 50.), label = Anchor("right shoulder")),
        (at = (224., 104.), label = Plain),
        (at = (222., 206.), label = Anchor("right hip")),
        (at = (98., 206.), label = Anchor("left hip")),
        (at = (96., 104.), label = Plain),
        (at = (94., 50.), label = Anchor("left shoulder"))
      ],
      stroke = (width = 3., color = "#2b4a6f"),
      fill = "#5b8bd0")),
    Polygon((
      name = "tank",
      points = [
        (at = (136., 40.), label = Plain),
        (at = (184., 40.), label = Plain),
        (at = (226., 50.), label = Anchor("right shoulder")),
        (at = (224., 104.), label = Plain),
        (at = (96., 104.), label = Plain),
        (at = (94., 50.), label = Anchor("left shoulder"))
      ],
      stroke = (width = 2., color = "#8a5a44"),
      fill = "#f1c27d")),
    Polygon((
      name = "tank",
      points = [
        (at = (140., 40.), label = Plain),
        (at = (160., 60.), label = Anchor("neck")),
        (at = (180., 40.), label = Plain),
        (at = (196., 40.), label = Plain),
        (at = (204., 64.), label = Plain),
        (at = (214., 86.), label = Plain),
        (at = (224., 104.), label = Plain),
        (at = (222., 206.), label = Anchor("right hip")),
        (at = (98., 206.), label = Anchor("left hip")),
        (at = (96., 104.), label = Plain),
        (at = (106., 86.), label = Plain),
        (at = (116., 64.), label = Plain),
        (at = (124., 40.), label = Plain)
      ],
      stroke = (width = 3., color = "#2b4a6f"),
      fill = "#5b8bd0")),
    Path((
      name = "stitching",
      points = [
        (at = (104., 194.), label = Plain),
        (at = (216., 194.), label = Plain)
      ],
      stroke = (width = 1., color = "#dce8f7")))
  ],
  current = 0, chosen = -1, held = false, moved = false)) | Macro(_) => (? : u_.Expansion) end) in
let shirt_style = (let u_ = Drawing.choice@<Style>(
  [("t-shirt", TShirt), ("long sleeves", LongSleeves), ("tank top", TankTop)]) in case u_.expand | Functional(f_) => f_(TShirt) | Macro(_) => (? : u_.Expansion) end) in
let shirt_width = (let u_ = Drawing.slider("shirt width", 10, 120) in case u_.expand | Functional(f_) => f_(66) | Macro(_) => (? : u_.Expansion) end) in
let shirt_height = (let u_ = Drawing.slider("shirt height", 20, 300) in case u_.expand | Functional(f_) => f_(146) | Macro(_) => (? : u_.Expansion) end) in
let torso =
  Drawing.named(shirts, case shirt_style | TankTop => "tank" | _ => "shirt" end)
  @ Drawing.named(shirts, "stitching") in
let shirt =
  case Drawing.anchor(torso, "neck")
  | Found((cx, cy)) =>
    stretch((torso, cx, cy, float_of_int(shirt_width) /. 66.,
             float_of_int(shirt_height) /. 146.))
  | Missing => torso
  end in
let arm_angle = (let u_ = Drawing.slider("arms (up / down)", -180, 180) in case u_.expand | Functional(f_) => f_(55) | Macro(_) => (? : u_.Expansion) end) in
let arm_length = (let u_ = Drawing.slider("arm length", 10, 600) in case u_.expand | Functional(f_) => f_(95) | Macro(_) => (? : u_.Expansion) end) in
let arm_width = (let u_ = Drawing.slider("arm width", 3, 60) in case u_.expand | Functional(f_) => f_(16) | Macro(_) => (? : u_.Expansion) end) in
let skin = "#f1c27d" in
let skin_line = (width = 2., color = "#8a5a44") in
let cloth = "#5b8bd0" in
let cloth_line = (width = 3., color = "#2b4a6f") in
let band = fun (name, (ax, ay), (bx, by), w, stroke, fill)
    : (String, Point, Point, Float, Stroke, String) ->
  let (dx, dy) = (bx -. ax, by -. ay) in
  let d = sqrt(dx *. dx +. dy *. dy) in
  let (nx, ny) =
    if d <. 0.001 then (0., 0.) else (0. -. dy /. d *. w /. 2., dx /. d *. w /. 2.) in
  Polygon((
    name = name,
    points = [
      (at = (ax +. nx, ay +. ny), label = Plain),
      (at = (bx +. nx, by +. ny), label = Plain),
      (at = (bx -. nx, by -. ny), label = Plain),
      (at = (ax -. nx, ay -. ny), label = Plain)],
    stroke = stroke, fill = fill)) in
let ring : (Int, Point, Float) -> [Vertex] =
  fun (i, (cx, cy), r) ->
    if i == 20 then []
    else
      let t = 2. *. pi *. float_of_int(i) /. 20. in
      (at = (cx +. r *. cos(t), cy +. r *. sin(t)), label = Plain)
      :: ring((i + 1, (cx, cy), r)) in
let disc = fun (name, c, r, stroke, fill) : (String, Point, Float, Stroke, String) ->
  Polygon((name = name, points = ring((0, c, r)), stroke = stroke, fill = fill)) in
let sleeve = case shirt_style | TShirt => 0.38 | LongSleeves => 0.95 | TankTop => 0. end in
let arm = fun (side, shoulder) : (Float, Found) ->
  case shoulder
  | Missing => ([], [], [], [])
  | Found((sx, sy)) =>
    let a = float_of_int(arm_angle) *. pi /. 180. in
    let len = float_of_int(arm_length) in
    let w = float_of_int(arm_width) in
    let (rx, ry) = (sx -. side *. 12., sy +. 12.) in
    let along = fun k : Float -> (rx +. side *. k *. len *. cos(a), ry +. k *. len *. sin(a)) in
    ([band(("arm", (rx, ry), along(1.), w, skin_line, skin))],
     (if sleeve >. 0.
      then [band(("sleeve", (rx, ry), along(sleeve), w +. 14., cloth_line, cloth))]
      else []),
     (if sleeve >. 0.
      then [band(("sleeve", (rx, ry), along(sleeve), w +. 9., (width = 0., color = cloth), cloth))]
      else [band(("arm", (rx, ry), along(0.2), w -. 1., (width = 0., color = skin), skin))]),
     [disc(("hand", along(1.), 14., skin_line, skin))])
  end in
let (right_arm, right_sleeve, right_join, right_hand) =
  arm((1., Drawing.anchor(shirt, "right shoulder"))) in
let (left_arm, left_sleeve, left_join, left_hand) =
  arm((-1., Drawing.anchor(shirt, "left shoulder"))) in
let picture =
  Drawing.frame((-10., -40., 330., 330.))
  @ right_arm @ left_arm @ right_sleeve @ left_sleeve @ shirt
  @ right_join @ left_join @ right_hand @ left_hand in
let (drawn) = (let u_ = Drawing.picture in (? : u_.Expansion)) in
(Drawing.anchor(drawn, "right shoulder"), Drawing.anchor(drawn, "left shoulder"))|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=[
        "Params",
        "blob",
        "brow",
        "brow_pair",
        "bumps",
        "bumps_at",
        "byte",
        "clamp",
        "confetti",
        "crack",
        "css",
        "digit",
        "digits",
        "drawing_h",
        "drawing_y",
        "drips",
        "eye",
        "family",
        "fan",
        "fill",
        "hex2",
        "hot",
        "hot_css",
        "init_from_params",
        "lid",
        "lips",
        "lower_head",
        "modulo",
        "mood",
        "mouth",
        "of_hex",
        "open_mouth",
        "own_slider",
        "params_from_model",
        "piece",
        "pieces",
        "pieces_n",
        "preset",
        "ray",
        "rays_up",
        "rgb",
        "shape",
        "shown_if",
        "sick_colors",
        "sick_pile",
        "sides_of",
        "teeth_of",
        "to_hex",
        "tooth",
        "up_fan",
        "whole_head",
        "width_px",
        "yellow",
      ],
      "emotion-kids",
      {hz|type Feature = + Mouth + Brow in
type Drag = + Idle + Held(Feature, Int, Int) in
let slider : (? -> {type Model = Int; type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>}) =
  fun (label, lo, hi, track) : (String, Int, Int, String) -> {
  type Model = Int;
  type Action = Int;
  type Expansion = Int;
  let init = Pure((lo + hi) / 2);
  let update = fun _m : Model -> fun a : Action -> Pure(a);
  let view = fun m : Model -> Pure(
    Html.div(
      [Attr.style([("display", "flex"), ("gap", "0.5em"),
                   ("align-items", "center"),
                   ("font-family", "var(--code-font)"),
                   ("font-size", "0.8em")])],
      [Html.span([Attr.style([("white-space", "nowrap")])], [Html.text(label)]),
       Html.input([
         Attr.type_("range"),
         Attr.min(string_of_int(lo)), Attr.max(string_of_int(hi)),
         Attr.value(string_of_int(m)),
         Attr.style([("background", track), ("border-radius", "4px"), ("flex", "1"), ("min-width", "0")]),
         Attr.on_input(fun s -> int_of_string(s))
       ]),
       Html.span([Attr.style([("white-space", "nowrap"), ("min-width", "3ch")])], [Html.text(string_of_int(m))])]));
  let expand = Functional(fun m : Model -> m);
  let shape = Inline(34)
} in
let head_picker : {type Model = Int; type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let rgb; let yellow; let digits; let hex2; let to_hex; let digit; let byte; let of_hex; let css; let preset; let shape>>} =
  {
  type Model = Int;
  type Action = Int;
  type Expansion = Int;
  let rgb = fun (r, g, b) : (Int, Int, Int) -> r * 65536 + g * 256 + b;
  let yellow = 13606912;
  let init = Pure(yellow);
  let update = fun _m : Model -> fun a : Action -> Pure(a);
  let digits = "0123456789abcdef";
  let hex2 = fun n : Int ->
    string_sub((digits, n / 16, 1)) ++ string_sub((digits, int_mod(n, 16), 1));
  let to_hex = fun c : Int ->
    "#" ++ hex2(c / 65536) ++ hex2(int_mod(c / 256, 256)) ++ hex2(int_mod(c, 256));
  let digit = fun ch : String ->
    let i = string_search((string_lowercase(ch), digits, 0)) in
    if i < 0 then 0 else i;
  let byte = fun (s, i) : (String, Int) ->
    digit(string_sub((s, i, 1))) * 16 + digit(string_sub((s, i + 1, 1)));
  let of_hex = fun s : String ->
    if string_length(s) == 7
    then byte((s, 1)) * 65536 + byte((s, 3)) * 256 + byte((s, 5))
    else yellow;
  let css = fun c : Int ->
    "rgb(" ++ string_of_int(c / 65536) ++ " " ++ string_of_int(int_mod(c / 256, 256))
    ++ " " ++ string_of_int(int_mod(c, 256)) ++ ")";
  let preset = fun (name, c, ink, m) : (String, Int, String, Int) ->
    Html.button(
      [Attr.on_click(c),
       Attr.style([("background", css(c)), ("color", ink),
                   ("font-family", "var(--code-font)"), ("font-size", "0.8em"),
                   ("border-radius", "4px"),
                   ("border", if c == m then "2px solid black" else "1px solid #888")])],
      [Html.text(name)]);
  let view = fun m : Model -> Pure(
    Html.div(
      [Attr.style([("display", "flex"), ("gap", "0.5em"),
                   ("align-items", "center"),
                   ("font-family", "var(--code-font)"),
                   ("font-size", "0.8em")])],
      [Html.span([Attr.style([("white-space", "nowrap")])], [Html.text("head color")]),
       Html.input([
         Attr.type_("color"), Attr.value(to_hex(m)),
         Attr.on_input(fun s -> of_hex(s)),
         Attr.style([("width", "2.5em"), ("height", "1.6em"), ("padding", "0")])]),
       preset(("angry", rgb((220, 20, 60)), "white", m)),
       preset(("sick", rgb((140, 190, 50)), "black", m)),
       preset(("alien", rgb((170, 178, 186)), "black", m)),
       preset(("yellow", yellow, "black", m))]));
  let expand = Functional(fun m : Model -> m);
  let shape = Inline(52)
} in
let boom_dial = slider("explode", 0, 100, "none") in
let candy_dial = slider("candy", 0, 100, "none") in
let eye_dial = slider("eye size", 0, 100, "none") in
let side_dial = slider("side lines", 0, 100, "none") in
let ray_dial = slider("head rays", 0, 100, "none") in
let teeth_dial = slider("teeth", 0, 5, "none") in
let open_dial = slider("mouth open", 0, 100, "none") in
let toggle : (? -> {type Model = Bool; type Action = Bool; type Expansion = Bool; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>}) =
  fun label : String -> {
  type Model = Bool;
  type Action = Bool;
  type Expansion = Bool;
  let init = Pure(false);
  let update = fun _m : Model -> fun a : Action -> Pure(a);
  let view = fun m : Model -> Pure(
    Html.button(
      [Attr.on_click(if m then false else true),
       Attr.style([("font-family", "var(--code-font)"),
                   ("font-size", "0.8em")])],
      [Html.text(label ++ (if m then ": on" else ": off"))]));
  let expand = Functional(fun m : Model -> m);
  let shape = Inline(20)
} in
let star_toggle = toggle("star eyes") in
let heart_toggle = toggle("heart eyes") in
let x_toggle = toggle("x eyes") in
let unibrow_toggle = toggle("unibrow") in
type Params = (smile = Int, brow = Int, sickness = Int) in
let kid_face : {<<type Params = (smile = Int, brow = Int, sickness = Int); >>type Model = (smile = Int, brow = Int, drag = Drag,
     color = SpliceRef, burst = SpliceRef, candy = SpliceRef,
     stars = SpliceRef, hearts = SpliceRef, eyes = SpliceRef,
     sides = SpliceRef, rays = SpliceRef, teeth = SpliceRef,
     opening = SpliceRef, x_eyes = SpliceRef, sickness = Int,
     unibrow = SpliceRef); type Action = + Down(Int) + MoveTo(Int) + Up + SetSmile(Int) + SetBrow(Int)
    + SetSick(Int); type Expansion = (feeling = String, smile = Int, brow = Int, exploded = Int,
     candy = Int, eyes = String, eye_size = Int, side_lines = Int,
     rays = Int, teeth = Int, mouth_open = Int, sickness = Int,
     unibrow = Bool); let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let clamp; let params_from_model; let init_from_params; let width_px; let drawing_h; let drawing_y; let family; let mood; let fill; let mouth; let lips; let open_mouth; let brow; let brow_pair; let whole_head; let lower_head; let lid; let crack; let pieces_n; let modulo; let confetti; let piece; let pieces; let eye; let ray; let fan; let sides_of; let up_fan; let rays_up; let tooth; let teeth_of; let sick_colors; let shown_if; let blob; let drips; let bumps_at; let bumps; let sick_pile; let hot_css; let hot; let own_slider; let shape>>} =
  {
  type Model =
    (smile = Int, brow = Int, drag = Drag,
     color = SpliceRef, burst = SpliceRef, candy = SpliceRef,
     stars = SpliceRef, hearts = SpliceRef, eyes = SpliceRef,
     sides = SpliceRef, rays = SpliceRef, teeth = SpliceRef,
     opening = SpliceRef, x_eyes = SpliceRef, sickness = Int,
     unibrow = SpliceRef);
  type Action =
    + Down(Int) + MoveTo(Int) + Up + SetSmile(Int) + SetBrow(Int)
    + SetSick(Int);
  type Expansion =
    (feeling = String, smile = Int, brow = Int, exploded = Int,
     candy = Int, eyes = String, eye_size = Int, side_lines = Int,
     rays = Int, teeth = Int, mouth_open = Int, sickness = Int,
     unibrow = Bool);
  let init =
    let Pure( c ) = new_splice((IntT, Some(IntLit(13606912)))) in
    let Pure( b ) = new_splice((IntT, Some(IntLit(0)))) in
    let Pure( k ) = new_splice((IntT, Some(IntLit(50)))) in
    let Pure( st ) = new_splice((BoolT, Some(BoolLit(false)))) in
    let Pure( ht ) = new_splice((BoolT, Some(BoolLit(false)))) in
    let Pure( e ) = new_splice((IntT, Some(IntLit(50)))) in
    let Pure( sd ) = new_splice((IntT, Some(IntLit(0)))) in
    let Pure( r ) = new_splice((IntT, Some(IntLit(0)))) in
    let Pure( t ) = new_splice((IntT, Some(IntLit(0)))) in
    let Pure( o ) = new_splice((IntT, Some(IntLit(0)))) in
    let Pure( xe ) = new_splice((BoolT, Some(BoolLit(false)))) in
    let Pure( ub ) = new_splice((BoolT, Some(BoolLit(true)))) in
    Pure((smile = 50, brow = 40, drag = Idle, color = c, burst = b,
          candy = k, stars = st, hearts = ht, eyes = e, sides = sd,
          rays = r, teeth = t, opening = o, x_eyes = xe, sickness = 0,
          unibrow = ub));
  let clamp = fun n : Int -> if n < 0 then 0 else if n > 100 then 100 else n;
  type Params = (smile = Int, brow = Int, sickness = Int);
  let params_from_model = fun m : Model ->
    (smile = m.smile, brow = m.brow, sickness = m.sickness);
  let init_from_params = fun (p, old) : (Params, Model) ->
    ((smile = clamp(p.smile), brow = clamp(p.brow), drag = Idle,
          color = old.color, burst = old.burst, candy = old.candy,
          stars = old.stars, hearts = old.hearts, eyes = old.eyes,
          sides = old.sides, rays = old.rays, teeth = old.teeth,
          opening = old.opening, x_eyes = old.x_eyes,
          sickness = clamp(p.sickness), unibrow = old.unibrow));
  let width_px = 220;
  let drawing_h = fun sick : Int -> if sick > 0 then 430 else 300;
  let drawing_y = fun py : Int -> py * 10 / 11 - 80;
  let update = fun m : Model -> fun a : Action ->
    let with_drag = fun (smile, brow, drag, sick) : (Int, Int, Drag, Int) ->
      (smile = smile, brow = brow, drag = drag, color = m.color,
       burst = m.burst, candy = m.candy, stars = m.stars,
       hearts = m.hearts, eyes = m.eyes, sides = m.sides,
       rays = m.rays, teeth = m.teeth, opening = m.opening,
       x_eyes = m.x_eyes, sickness = sick, unibrow = m.unibrow) in
    Pure(
      case a
      | Down(y) =>
        if drawing_y(y) < 88 then with_drag((m.smile, m.brow, Held(Brow, m.brow, y), m.sickness))
        else with_drag((m.smile, m.brow, Held(Mouth, m.smile, y), m.sickness))
      | MoveTo(y) =>
        case m.drag
        | Idle => m
        | Held(Mouth, v0, y0) =>
          with_drag((clamp(v0 + 2 * (y - y0)), m.brow, m.drag, m.sickness))
        | Held(Brow, v0, y0) =>
          with_drag((m.smile, clamp(v0 + 2 * (y - y0)), m.drag, m.sickness))
        end
      | Up => with_drag((m.smile, m.brow, Idle, m.sickness))
      | SetSmile(v) => with_drag((clamp(v), m.brow, Idle, m.sickness))
      | SetBrow(v) => with_drag((m.smile, clamp(v), Idle, m.sickness))
      | SetSick(v) => with_drag((m.smile, m.brow, Idle, clamp(v)))
      end);
  let family = fun c : Int ->
    let r = c / 65536 in
    let g = int_mod(c / 256, 256) in
    let b = int_mod(c, 256) in
    let d = fun (pr, pg, pb) : (Int, Int, Int) ->
      (r - pr) * (r - pr) + (g - pg) * (g - pg) + (b - pb) * (b - pb) in
    let d0 = d((220, 20, 60)) in
    let d1 = d((140, 190, 50)) in
    let d2 = d((170, 178, 186)) in
    let d3 = d((207, 160, 0)) in
    if d0 <= d1 && d0 <= d2 && d0 <= d3 then 0
    else if d1 <= d2 && d1 <= d3 then 1
    else if d2 <= d3 then 2
    else 3;
  let mood = fun (f, brow, smile) : (Int, Int, Int) ->
    let up = brow < 50 in
    let smiling = smile >= 50 in
    if f == 0 then
      (if up then (if smiling then "disgusted" else "shocked")
       else (if smiling then "mischievous" else "angry"))
    else if f == 1 then
      (if up then (if smiling then "sick" else "relieved")
       else (if smiling then "queasy" else "grumpy"))
    else if f == 2 then
      (if up then (if smiling then "curious" else "puzzled")
       else (if smiling then "scheming" else "homesick"))
    else
      (if up then (if smiling then "happy" else "worried")
       else (if smiling then "determined" else "sulky"));
  let fill = fun c : Int ->
    "rgb(" ++ string_of_int(c / 65536) ++ " " ++ string_of_int(int_mod(c / 256, 256))
    ++ " " ++ string_of_int(int_mod(c, 256)) ++ ")";
  let mouth = fun v : Int ->
    "M60 150 Q100 " ++ string_of_int(110 + 4 * v / 5) ++ " 140 150";
  let lips = fun (v, o) : (Int, Int) ->
    let q = 110 + 4 * v / 5 in
    let bend = q - 150 in
    let dir = if bend < 0 then 0 - 1 else 1 in
    let extreme = if bend < 0 then 0 - bend else bend in
    let even = 36 * o * (40 - extreme) / 4000 in
    let far = q + dir * even in
    let near = q + (150 - q) * o / 100 - dir * even in
    if far < near then (far, near) else (near, far);
  let open_mouth = fun (v, o) : (Int, Int) ->
    if o == 0 then mouth(v)
    else
      let (upper, lower) = lips((v, o)) in
      "M60 150 Q100 " ++ string_of_int(lower) ++ " 140 150 Q100 "
      ++ string_of_int(upper) ++ " 60 150 Z";
  let brow = fun v : Int ->
    "M55 78 Q100 " ++ string_of_int(50 + 2 * v / 5) ++ " 145 78";
  let brow_pair = fun v : Int ->
    let inner = 66 + v * 24 / 100 in
    let top = (if inner < 80 then inner else 80) - 8 in
    "M48 80 Q68 " ++ string_of_int(top) ++ " 88 " ++ string_of_int(inner)
    ++ " M152 80 Q132 " ++ string_of_int(top) ++ " 112 " ++ string_of_int(inner);
  let whole_head = "M38 60 A80 80 0 1 0 162 60 A80 80 0 0 0 38 60 Z";
  let lower_head = "M38 60 A80 80 0 1 0 162 60 Z";
  let lid = "M38 60 A80 80 0 0 1 162 60 Z";
  let crack = "M38 60 L52 52 L66 63 L80 51 L94 63 L108 51 L122 63 L136 51 L150 62 L162 60";
  let pieces_n = 40;
  let modulo = fun (a, n) : (Int, Int) -> a - (a / n) * n;
  let confetti =
    ["deeppink", "orange", "dodgerblue", "limegreen", "gold",
     "mediumpurple", "red"];
  let piece = fun (i, shown, burst) : (Int, Int, Int) ->
    let x = 100 + (modulo((i * 53, 190)) - 95) * burst / 100 in
    let y = 60 - (15 + modulo((i * 29, 125))) * burst / 100 in
    let spin = modulo((i * 67, 360)) * burst / 100 in
    let kind = modulo((i, 5)) in
    Html.node("g",
      [Attr.create("transform",
         "translate(" ++ string_of_int(x) ++ " " ++ string_of_int(y)
         ++ ") rotate(" ++ string_of_int(spin) ++ ")"),
       Attr.create("opacity", if i < shown then "1" else "0")],
      [if kind < 3 then
         Html.node("text",
           [Attr.create("font-size", string_of_int(16 + modulo((i * 7, 11)))),
            Attr.create("text-anchor", "middle"),
            Attr.create("dominant-baseline", "middle")],
           [Html.text(nth((["🍬", "🍭", "🍫"], kind)))])
       else
         Html.node("rect",
           [Attr.create("x", "-6"), Attr.create("y", "-3"),
            Attr.create("width", "12"), Attr.create("height", "6"),
            Attr.create("fill", nth((confetti, modulo((i, 7)))))], [])]);
  let pieces = fun (i, shown, burst) : (Int, Int, Int) ->
    if i >= pieces_n then []
    else piece((i, shown, burst)) :: pieces((i + 1, shown, burst));
  let eye = fun (x, size, stars, hearts, xs) : (Int, Int, Bool, Bool, Bool) ->
    let r = 6 + size / 7 in
    let glyph = fun (g, gx, gy, gs) : (String, Int, Int, Int) ->
      Html.node("text",
        [Attr.create("x", string_of_int(gx)), Attr.create("y", string_of_int(gy)),
         Attr.create("font-size", string_of_int(gs)),
         Attr.create("text-anchor", "middle"),
         Attr.create("dominant-baseline", "central")],
        [Html.text(g)]) in
    if xs then
      Html.node("path",
        [Attr.create("d",
           "M" ++ string_of_int(x - r) ++ " " ++ string_of_int(100 - r)
           ++ " L" ++ string_of_int(x + r) ++ " " ++ string_of_int(100 + r)
           ++ " M" ++ string_of_int(x - r) ++ " " ++ string_of_int(100 + r)
           ++ " L" ++ string_of_int(x + r) ++ " " ++ string_of_int(100 - r)),
         Attr.create("stroke", "black"),
         Attr.create("stroke-width", string_of_int(3 + r / 6)),
         Attr.create("stroke-linecap", "round")], [])
    else if hearts then
      Html.node("g", [],
        [glyph(("❤️", x, 100, r * 3))]
        @ (if stars then [glyph(("⭐", x + r, 100 - r, r * 3 / 2))] else []))
    else if stars then glyph(("⭐", x, 100, r * 3))
    else
      Html.node("circle",
        [Attr.create("cx", string_of_int(x)), Attr.create("cy", "100"),
         Attr.create("r", string_of_int(r))], []);
  let ray = fun (cx, cy, r0, len, width, color, dx, dy)
      : (Int, Int, Int, Int, Int, String, Int, Int) ->
    Html.node("line",
      [Attr.create("x1", string_of_int(cx + r0 * dx / 100)),
       Attr.create("y1", string_of_int(cy + r0 * dy / 100)),
       Attr.create("x2", string_of_int(cx + (r0 + len) * dx / 100)),
       Attr.create("y2", string_of_int(cy + (r0 + len) * dy / 100)),
       Attr.create("stroke", color),
       Attr.create("stroke-width", string_of_int(width)),
       Attr.create("stroke-linecap", "round"),
       Attr.create("stroke-opacity", if len > 0 then "1" else "0")], []);
  let fan = [(100, 100), (94, 134), (94, 66), (77, 164), (77, 36)];
  let sides_of = fun (i, v, ds) : (Int, Int, [(Int, Int)]) ->
    case ds
    | [] => []
    | (dx, oy) :: rest =>
      let dy = oy - 100 in
      let shown = if v == 0 then 0 else 1 + v * 4 / 100 in
      let len = if i < shown then 8 + v * 35 / 100 else 0 in
      let width = 2 + v / 25 in
      let color = nth((["#999999", "#666666", "#333333", "black", "black"], v / 26)) in
      ray((100, 111, 86, len, width, color, dx, dy))
      :: ray((100, 111, 86, len, width, color, 0 - dx, dy))
      :: sides_of((i + 1, v, rest))
    end;
  let up_fan =
    [(100, 100), (134, 94), (66, 94), (164, 77), (36, 77), (187, 50),
     (13, 50)];
  let rays_up = fun (len, width, ds) : (Int, Int, [(Int, Int)]) ->
    case ds
    | [] => []
    | (ox, up) :: rest =>
      ray((100, 60, 18, len, width, "orange", ox - 100, 0 - up))
      :: rays_up((len, width, rest))
    end;
  let tooth = fun (j, n, upper, lower, big) : (Int, Int, Int, Int, Int) ->
    let d = n + 1 in
    let x = 60 + 80 * j / d in
    let up = j - (j / 2) * 2 == 1 in
    let q = if up then lower else upper in
    let y = 150 + 2 * j * (d - j) * (q - 150) / (d * d) in
    let tip = if up then y - big else y + big in
    Html.node("polygon",
      [Attr.create("points",
         string_of_int(x - 6) ++ "," ++ string_of_int(y) ++ " "
         ++ string_of_int(x + 6) ++ "," ++ string_of_int(y) ++ " "
         ++ string_of_int(x) ++ "," ++ string_of_int(tip)),
       Attr.create("fill", "white"), Attr.create("stroke", "black"),
       Attr.create("stroke-width", "2"),
       Attr.create("visibility", if j <= n then "visible" else "hidden")], []);
  let teeth_of = fun (j, n, upper, lower, big) : (Int, Int, Int, Int, Int) ->
    if j > 5 then []
    else tooth((j, n, upper, lower, big)) :: teeth_of((j + 1, n, upper, lower, big));
  let sick_colors = ["yellowgreen", "#c8c84a", "olivedrab", "#b5c22e"];
  let shown_if = fun on : Bool -> Attr.create("visibility", if on then "visible" else "hidden");
  let blob = fun (x, y, r, i, on) : (Int, Int, Int, Int, Bool) ->
    Html.node("circle",
      [Attr.create("cx", string_of_int(x)), Attr.create("cy", string_of_int(y)),
       Attr.create("r", string_of_int(r)),
       Attr.create("fill", nth((sick_colors, modulo((i, 4))))),
       Attr.create("stroke", "#6b7a1f"), Attr.create("stroke-width", "1"),
       shown_if(on)], []);
  let drips = fun (j, from, to, size, on) : (Int, Int, Int, Int, Bool) ->
    if j >= 6 then []
    else
      blob((100 + (if modulo((j, 2)) == 0 then 0 - 4 else 4),
            from + (to - from) * (j + 1) / 6, size - modulo((j, 3)), j, on))
      :: drips((j + 1, from, to, size, on));
  let bumps_at =
    [(8, 15, 7), (20, 40, 8), (30, 62, 8), (40, 88, 9), (50, 96, 8),
     (60, 88, 9), (70, 62, 8), (80, 40, 8), (92, 15, 7), (25, 12, 6)];
  let bumps = fun (i, bs, rx, ry, p) : (Int, [(Int, Int, Int)], Int, Int, Int) ->
    case bs
    | [] => []
    | (bx, by, br) :: rest =>
      blob((100 + (bx - 50) * 2 * rx / 100, 325 - by * ry / 100,
            1 + br * p / 100, i, p > 0))
      :: bumps((i + 1, rest, rx, ry, p))
    end;
  let sick_pile = fun (s, mouth_y) : (Int, Int) ->
    let p = if s > 30 then (s - 30) * 100 / 70 else 0 in
    let rx = 6 + p * 84 / 100 in
    let ry = 3 + p * 42 / 100 in
    let top = 325 - ry in
    let reach = mouth_y + (top - mouth_y) * (if s < 40 then s else 40) / 40 in
    let size = 3 + s / 12 in
    [Html.node("path",
       [Attr.create("d",
          "M100 " ++ string_of_int(mouth_y) ++ " Q93 "
          ++ string_of_int((mouth_y + reach) / 2) ++ " 100 " ++ string_of_int(reach)),
        Attr.create("fill", "none"), Attr.create("stroke", "yellowgreen"),
        Attr.create("stroke-width", string_of_int(4 + s / 10)),
        Attr.create("stroke-linecap", "round"), shown_if(s > 0)], []),
     Html.node("path",
       [Attr.create("d",
          "M" ++ string_of_int(100 - rx) ++ " 325 A" ++ string_of_int(rx) ++ " "
          ++ string_of_int(ry) ++ " 0 0 1 " ++ string_of_int(100 + rx) ++ " 325 Z"),
        Attr.create("fill", "#a8b83a"), Attr.create("stroke", "#6b7a1f"),
        Attr.create("stroke-width", "2"), shown_if(p > 0)], [])]
    @ bumps((0, bumps_at, rx, ry, p))
    @ drips((0, mouth_y, reach, size, s > 0))
    @ [Html.node("g", [shown_if(s == 100)],
         [Html.node("circle", [Attr.create("cx", "84"), Attr.create("cy", "301"), Attr.create("r", "5")], []),
          Html.node("circle", [Attr.create("cx", "116"), Attr.create("cy", "301"), Attr.create("r", "5")], []),
          Html.node("path",
            [Attr.create("d", "M84 318 Q100 306 116 318"), Attr.create("fill", "none"),
             Attr.create("stroke", "black"), Attr.create("stroke-width", "3"),
             Attr.create("stroke-linecap", "round")], [])])];
  let hot_css =
    ".kid-hot:hover > .kid-line { stroke: #1f6feb; }"
    ++ " .kid-hit { stroke: transparent; fill: none; pointer-events: stroke; }";
  let hot = fun (d, attrs) : (String, [Attr.T]) ->
    Html.node("g", [Attr.create("class", "kid-hot")],
      [Html.node("path", [Attr.create("d", d), Attr.create("class", "kid-line")] @ attrs, []),
       Html.node("path",
         [Attr.create("d", d), Attr.create("class", "kid-hit"),
          Attr.create("stroke-width", "22")], [])]);
  let own_slider = fun (label, v, act) : (String, Int, Int -> Action) ->
    Html.div(
      [Attr.style([("display", "flex"), ("gap", "0.5em"),
                   ("align-items", "center"),
                   ("font-family", "var(--code-font)"),
                   ("font-size", "0.8em")])],
      [Html.span([Attr.style([("white-space", "nowrap")])], [Html.text(label)]),
       Html.input([
         Attr.type_("range"), Attr.min("0"), Attr.max("100"), Attr.style([("flex", "1"), ("min-width", "0")]),
         Attr.value(string_of_int(v)),
         Attr.on_input(fun s -> act(int_of_string(s)))
       ]),
       Html.span([Attr.style([("white-space", "nowrap"), ("min-width", "3ch")])], [Html.text(string_of_int(v))])]);
  let view = fun m : Model ->
    let Pure( c_res ) = eval_splice(m.color) in
    let Pure( b_res ) = eval_splice(m.burst) in
    let Pure( k_res ) = eval_splice(m.candy) in
    let Pure( st_res ) = eval_splice(m.stars) in
    let Pure( ht_res ) = eval_splice(m.hearts) in
    let Pure( e_res ) = eval_splice(m.eyes) in
    let Pure( sd_res ) = eval_splice(m.sides) in
    let Pure( r_res ) = eval_splice(m.rays) in
    let Pure( t_res ) = eval_splice(m.teeth) in
    let Pure( o_res ) = eval_splice(m.opening) in
    let Pure( xe_res ) = eval_splice(m.x_eyes) in
    let Pure( ub_res ) = eval_splice(m.unibrow) in
    let c = case c_res
      | Some(Val(n)) => (if n < 0 then 0 else if n > 16777215 then 16777215 else n)
      | _ => 13606912 end in
    let b = case b_res | Some(Val(n)) => clamp(n) | _ => 0 end in
    let k = case k_res | Some(Val(n)) => clamp(n) | _ => 0 end in
    let st = case st_res | Some(Val(v)) => v | _ => false end in
    let ht = case ht_res | Some(Val(v)) => v | _ => false end in
    let e = case e_res | Some(Val(n)) => clamp(n) | _ => 50 end in
    let sd = case sd_res | Some(Val(n)) => clamp(n) | _ => 0 end in
    let r = case r_res | Some(Val(n)) => clamp(n) | _ => 0 end in
    let t = case t_res | Some(Val(n)) => (if n < 0 then 0 else if n > 5 then 5 else n) | _ => 0 end in
    let o = case o_res | Some(Val(n)) => clamp(n) | _ => 0 end in
    let xe = case xe_res | Some(Val(v)) => v | _ => false end in
    let sk = m.sickness in
    let view_h = drawing_h(sk) in
    let ub = case ub_res | Some(Val(v)) => v | _ => true end in
    let ray_len = if r == 0 then 0 else (15 + r * 6 / 10) * b / 100 in
    let shown = if k * b >= 2500 then pieces_n else k * b * pieces_n / 2500 in
    let lift = b * 7 / 10 in
    let tilt = b / 4 in
    let head_fill = fill(c) in
    let (upper_lip, lower_lip) = lips((m.smile, o)) in
    let part = fun d : String ->
      Html.node("path",
        [Attr.create("d", d), Attr.create("fill", head_fill),
         Attr.create("stroke", "black"), Attr.create("stroke-width", "3")], []) in
    Pure(
      Html.div([],
        [Html.div(
          [Attr.create("data-hint", "drag the brow or the mouth up/down"),
           Attr.style([("cursor", "ns-resize"), ("padding-bottom", "16px")])],
          [Html.node("svg",
          [Attr.create("viewBox", "0 -80 200 " ++ string_of_int(view_h)),
           Attr.width(string_of_int(width_px)),
           Attr.height(string_of_int(view_h * 11 / 10)),
           Attr.on_mouse_down_at(fun (_x, y) -> Down(y)),
           Attr.on_mouse_move_at(fun (_x, y) -> MoveTo(y)),
           Attr.on_mouse_up_at(fun _p -> Up)],
          [Html.node("style", [], [Html.text(hot_css)])]
          @ sides_of((0, sd, fan))
          @ [part(if b > 0 then lower_head else whole_head)]
          @ rays_up((ray_len, 3 + r / 25, up_fan))
          @ [Html.node("g",
               [Attr.create("transform",
                  "translate(0 " ++ string_of_int(0 - lift) ++ ") rotate("
                  ++ string_of_int(0 - tilt) ++ " 100 60)"),
                Attr.create("visibility", if b > 0 then "visible" else "hidden")],
               [part(lid)])]
           @ pieces((0, shown, b))
           @ [Html.node("path",
               [Attr.create("d", crack), Attr.create("fill", "none"),
                Attr.create("stroke", if b > 0 then "black" else "none"),
                Attr.create("stroke-width", "2")], []),
             eye((68, e, st, ht, xe)), eye((132, e, st, ht, xe)),
             hot((if ub then brow(m.brow) else brow_pair(m.brow),
               [Attr.create("stroke", "black"),
                Attr.create("fill", "transparent"),
                Attr.create("stroke-width", if ub then "7" else "6"),
                Attr.create("stroke-linecap", "round")])),
             hot((open_mouth((m.smile, o)),
               [Attr.create("stroke", "black"),
                Attr.create("fill", if o == 0 then "transparent" else "#5c1a1a"),
                Attr.create("stroke-width", "5"),
                Attr.create("stroke-linejoin", "round")]))]
           @ teeth_of((1, t, upper_lip, lower_lip, 10))
           @ sick_pile((sk, 150 + (lower_lip - 150) / 2))
           @ [Html.node("text",
               [Attr.create("x", "100"), Attr.create("y", string_of_int(view_h - 86)),
                Attr.create("text-anchor", "middle"),
                Attr.create("font-size", "18"),
                Attr.create("font-family", "var(--code-font)"), Attr.style([("fill", "var(--text-default)")])],
               [Html.text(mood((family(c), m.brow, m.smile)))])])]),
         own_slider(("smile", m.smile, fun v -> SetSmile(v))),
         own_slider(("brow", m.brow, fun v -> SetBrow(v))),
         own_slider(("sickness", m.sickness, fun v -> SetSick(v)))]));
  let expand = Macro(fun m : Model ->
    (quote_( fun c -> fun b -> fun k -> fun st -> fun ht -> fun e ->
       fun sd -> fun r -> fun t -> fun mo -> fun xe -> fun ub ->
       (feeling =
          (let cr = c / 65536 in
           let cg = int_mod(c / 256, 256) in
           let cb = int_mod(c, 256) in
           let d0 = (cr - 220) * (cr - 220) + (cg - 20) * (cg - 20) + (cb - 60) * (cb - 60) in
           let d1 = (cr - 140) * (cr - 140) + (cg - 190) * (cg - 190) + (cb - 50) * (cb - 50) in
           let d2 = (cr - 170) * (cr - 170) + (cg - 178) * (cg - 178) + (cb - 186) * (cb - 186) in
           let d3 = (cr - 207) * (cr - 207) + (cg - 160) * (cg - 160) + cb * cb in
           if d0 <= d1 && d0 <= d2 && d0 <= d3 then unquote_( StringLit(mood((0, m.brow, m.smile))) )
           else if d1 <= d2 && d1 <= d3 then unquote_( StringLit(mood((1, m.brow, m.smile))) )
           else if d2 <= d3 then unquote_( StringLit(mood((2, m.brow, m.smile))) )
           else unquote_( StringLit(mood((3, m.brow, m.smile))) )),
        smile = unquote_( IntLit(m.smile) ),
        brow = unquote_( IntLit(m.brow) ),
        exploded = b,
        candy = k * b / 100,
        eyes =
          if xe then "x"
          else if st then (if ht then "starry hearts" else "stars")
          else (if ht then "hearts" else "plain"),
        eye_size = e,
        side_lines = sd,
        rays = r * b / 100,
        teeth = t,
        mouth_open = mo,
        sickness = unquote_( IntLit(m.sickness) ),
        unibrow = ub)
     ),
     [m.color, m.burst, m.candy, m.stars, m.hearts, m.eyes, m.sides,
      m.rays, m.teeth, m.opening, m.x_eyes, m.unibrow]));
  let shape = fun m : Model ->
    if m.sickness > 0 then Block(30, 23) else Block(30, 18)
} in
let head = (let u_ = head_picker in case u_.expand | Functional(f_) => f_(13606912) | Macro(_) => (? : u_.Expansion) end) in
let boom = (let u_ = boom_dial in case u_.expand | Functional(f_) => f_(0) | Macro(_) => (? : u_.Expansion) end) in
let sweets = (let u_ = candy_dial in case u_.expand | Functional(f_) => f_(0) | Macro(_) => (? : u_.Expansion) end) in
let stars = (let u_ = star_toggle in case u_.expand | Functional(f_) => f_(false) | Macro(_) => (? : u_.Expansion) end) in
let hearts = (let u_ = heart_toggle in case u_.expand | Functional(f_) => f_(false) | Macro(_) => (? : u_.Expansion) end) in
let crosses = (let u_ = x_toggle in case u_.expand | Functional(f_) => f_(false) | Macro(_) => (? : u_.Expansion) end) in
let unibrow = (let u_ = unibrow_toggle in case u_.expand | Functional(f_) => f_(true) | Macro(_) => (? : u_.Expansion) end) in
let eyes = (let u_ = eye_dial in case u_.expand | Functional(f_) => f_(50) | Macro(_) => (? : u_.Expansion) end) in
let sides = (let u_ = side_dial in case u_.expand | Functional(f_) => f_(0) | Macro(_) => (? : u_.Expansion) end) in
let rays = (let u_ = ray_dial in case u_.expand | Functional(f_) => f_(0) | Macro(_) => (? : u_.Expansion) end) in
let teeth = (let u_ = teeth_dial in case u_.expand | Functional(f_) => f_(0) | Macro(_) => (? : u_.Expansion) end) in
let mouth = (let u_ = open_dial in case u_.expand | Functional(f_) => f_(0) | Macro(_) => (? : u_.Expansion) end) in
let (face) = (let u_ = kid_face in (? : u_.Expansion)) in
face|hz},
    ),
    slide(
      ~wrong=[],
      ~helpers=[
        "age",
        "bark_color",
        "bark_for",
        "button",
        "clamp_scale",
        "count",
        "cut",
        "depth",
        "draw",
        "feed",
        "fit_scale",
        "fork",
        "frame_h",
        "grow",
        "heal_time",
        "height_px",
        "leaf_at",
        "leaf_color",
        "leaf_size",
        "leaves_of",
        "next",
        "next_of",
        "next_shape",
        "prev_of",
        "scar",
        "season_button",
        "shape",
        "str",
        "style_text",
        "take",
        "thickness",
        "twigs_of",
        "width_px",
        "zoom",
        "zoom_button",
      ],
      "tree-care",
      {hz|type Season = + Fall + Winter + Spring + Summer in
type LeafShape = + Oak + Maple + Elm + Aspen in
type BarkType = + Smooth + Rough + Aspen in
type Tree =
  + Leaf(LeafShape)
  + Branch(BarkType, Tree, Tree)
  + Scar(BarkType, Int) in
type Step = + L + R in
type Census = (leaves=Int, branches=Int, scars=Int, season=Season) in
type GrowthStyle = + Percent(Int) + Constant(Int) in
let tree : {type Model = (tree=Tree, season=Season, growth=SpliceRef, seed=Int, scale=Int); type Action = + Next + Prev + SkipTo(Season) + Feed(GrowthStyle) + Trim([Step])
    + Zoom(Int); type Expansion = Census; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let next_of; let prev_of; let heal_time; let age; let bark_for; let next_shape; let next; let take; let fork; let scar; let leaves_of; let twigs_of; let grow; let feed; let cut; let depth; let frame_h; let clamp_scale; let fit_scale; let zoom; let count; let leaf_color; let leaf_size; let bark_color; let str; let thickness; let leaf_at; let draw; let season_button; let width_px; let height_px; let zoom_button; let style_text; let shape>>} =
  {
  type Model =
    (tree=Tree, season=Season, growth=SpliceRef, seed=Int, scale=Int);
  type Action =
    + Next + Prev + SkipTo(Season) + Feed(GrowthStyle) + Trim([Step])
    + Zoom(Int);
  type Expansion = Census;
  let init =
    let Pure( g ) = new_splice((AnyT, None)) in
    Pure((
      tree=Branch(Smooth, Leaf(Oak), Branch(Rough, Leaf(Maple), Leaf(Elm))),
      season=Spring,
      growth=g,
      seed=1,
      scale=100
    ));
  let next_of = fun s : Season ->
    case s | Spring => Summer | Summer => Fall | Fall => Winter
           | Winter => Spring end;
  let prev_of = fun s : Season ->
    case s | Spring => Winter | Winter => Fall | Fall => Summer
           | Summer => Spring end;
  let heal_time = fun s : Season ->
    case s | Winter => 4 | Fall => 3 | Spring => 2 | Summer => 1 end;
  let age = fun t : Tree ->
    case t
    | Leaf(_) => t
    | Scar(b, n) => if n <= 0 then Scar(b, 0) else Scar(b, n - 1)
    | Branch(b, l, r) => Branch(b, age(l), age(r))
    end;
  let bark_for : LeafShape -> BarkType = fun s ->
    case s | Oak => Rough | Maple => Smooth | Elm => Smooth
           | Aspen => Aspen end;
  let next_shape : LeafShape -> LeafShape = fun s ->
    case s | Oak => Maple | Maple => Elm | Elm => Aspen | Aspen => Oak end;
  let next = fun s : Int -> int_mod((75 * s + 74, 65537));
  let take = fun (k, n, s) : (Int, Int, Int) -> int_mod((next(s), n)) < k;
  let fork = fun (t, k, n, s) : (Tree, Int, Int, Int) ->
    case t
    | Leaf(sh) =>
      if take((k, n, s))
      then (Branch(bark_for(sh), Leaf(sh), Leaf(next_shape(sh))),
            k - 1, n - 1, next(s))
      else (t, k, n - 1, next(s))
    | Scar(_, _) => (t, k, n, s)
    | Branch(b, l, r) =>
      let (l2, k2, n2, s2) = fork((l, k, n, s)) in
      let (r2, k3, n3, s3) = fork((r, k2, n2, s2)) in
      (Branch(b, l2, r2), k3, n3, s3)
    end;
  let scar = fun (t, k, n, s, ttl) : (Tree, Int, Int, Int, Int) ->
    case t
    | Branch(b, Leaf(_), Leaf(_)) =>
      if take((k, n, s)) then (Scar(b, ttl), k - 1, n - 1, next(s))
      else (t, k, n - 1, next(s))
    | Branch(b, l, r) =>
      let (l2, k2, n2, s2) = scar((l, k, n, s, ttl)) in
      let (r2, k3, n3, s3) = scar((r, k2, n2, s2, ttl)) in
      (Branch(b, l2, r2), k3, n3, s3)
    | _ => (t, k, n, s)
    end;
  let leaves_of = fun t : Tree ->
    case t
    | Leaf(_) => 1
    | Branch(_, l, r) => leaves_of(l) + leaves_of(r)
    | _ => 0
    end;
  let twigs_of = fun t : Tree ->
    case t
    | Branch(_, Leaf(_), Leaf(_)) => 1
    | Branch(_, l, r) => twigs_of(l) + twigs_of(r)
    | _ => 0
    end;
  let grow = fun (t, n, s) : (Tree, Int, Int) ->
    let have = leaves_of(t) in
    if n <= 0 || have == 0 then (t, s)
    else if n <= have then
      let (t2, _, _, s2) = fork((t, n, have, s)) in (t2, s2)
    else
      let (t2, _, _, s2) = fork((t, have, have, s)) in
      grow((t2, n - have, s2));
  let feed = fun (t, style, ttl, s) : (Tree, GrowthStyle, Int, Int) ->
    case style
    | Constant(n) => grow((t, n, s))
    | Percent(p) =>
      if p > 0 then
        let k = leaves_of(t) * p / 100 in
        grow((t, if k < 1 then 1 else k, s))
      else if p < 0 then
        let n = twigs_of(t) in
        let k = n * (0 - p) / 100 in
        let (t2, _, _, s2) = scar((t, if k < 1 then 1 else k, n, s, ttl)) in
        (t2, s2)
      else (t, s)
    end;
  let cut = fun (t, path, ttl) : (Tree, [Step], Int) ->
    case path
    | [] => case t | Branch(b, _, _) => Scar(b, ttl) | _ => t end
    | step :: rest =>
      case t
      | Branch(b, l, r) =>
        case step
        | L => Branch(b, cut((l, rest, ttl)), r)
        | R => Branch(b, l, cut((r, rest, ttl)))
        end
      | _ => t
      end
    end;
  let depth = fun t : Tree ->
    case t
    | Branch(_, l, r) =>
      let a = depth(l) in
      let b = depth(r) in
      1 + (if a > b then a else b)
    | _ => 0
    end;
  let frame_h = fun t : Tree -> 40 + 20 * depth(t);
  let clamp_scale = fun s : Int -> if s < 50 then 50 else if s > 300 then 300 else s;
  let fit_scale = fun t : Tree -> clamp_scale(100 * 170 / frame_h(t));
  let zoom = fun (t, scale, z) : (Tree, Int, Int) ->
    if z == 0 then fit_scale(t) else clamp_scale(scale + 25 * z);
  let update = fun m : Model -> fun a : Action -> Pure(
    let rebuild = fun (tree, season, seed, scale) ->
      (tree=tree, season=season, growth=m.growth, seed=seed, scale=scale) in
    case a
    | Next => rebuild((age(m.tree), next_of(m.season), m.seed, m.scale))
    | Prev => rebuild((age(m.tree), prev_of(m.season), m.seed, m.scale))
    | SkipTo(s) => rebuild((age(m.tree), s, m.seed, m.scale))
    | Feed(style) =>
      let (t, seed) = feed((m.tree, style, heal_time(m.season), m.seed)) in
      rebuild((t, m.season, seed, m.scale))
    | Trim(path) =>
      rebuild((cut((m.tree, path, heal_time(m.season))), m.season, m.seed,
               m.scale))
    | Zoom(z) => rebuild((m.tree, m.season, m.seed, zoom((m.tree, m.scale, z))))
    end);
  let count = fun t : Tree ->
    case t
    | Leaf(_) => (leaves=1, branches=0, scars=0)
    | Scar(_, _) => (leaves=0, branches=0, scars=1)
    | Branch(_, l, r) =>
      let a = count(l) in
      let b = count(r) in
      (leaves=a.leaves + b.leaves,
       branches=a.branches + b.branches + 1,
       scars=a.scars + b.scars)
    end;
  let leaf_color = fun (s, season) : (LeafShape, Season) ->
    case season
    | Spring => "#7cb342"
    | Summer => "#2e7d32"
    | Winter => "none"
    | Fall =>
      case s
      | Oak => "#a1541f" | Maple => "#c62828"
      | Elm => "#f9a825" | Aspen => "#fdd835"
      end
    end;
  let leaf_size = fun season : Season ->
    case season | Spring => 3 | Summer => 6 | Fall => 5 | Winter => 0 end;
  let bark_color = fun b : BarkType ->
    case b | Smooth => "#8d6e63" | Rough => "#5d4037" | Aspen => "#cfd8dc" end;
  let str = string_of_int;
  let thickness = fun d : Int ->
    let t = 7 - d in if t < 1 then 1 else t;
  let leaf_at = fun (s, season, x, y) : (LeafShape, Season, Int, Int) ->
    let r = leaf_size(season) in
    if r == 0 then Html.node("g", [], [])
    else
      case s
      | Maple =>
        Html.node("polygon",
          [Attr.create("points",
             str(x) ++ "," ++ str(y - r) ++ " " ++ str(x + r) ++ "," ++ str(y)
             ++ " " ++ str(x) ++ "," ++ str(y + r) ++ " "
             ++ str(x - r) ++ "," ++ str(y)),
           Attr.create("fill", leaf_color((s, season)))], [])
      | Elm =>
        Html.node("ellipse",
          [Attr.create("cx", str(x)), Attr.create("cy", str(y)),
           Attr.create("rx", str(r + 2)), Attr.create("ry", str(r)),
           Attr.create("fill", leaf_color((s, season)))], [])
      | _ =>
        Html.node("circle",
          [Attr.create("cx", str(x)), Attr.create("cy", str(y)),
           Attr.create("r", str(r)),
           Attr.create("fill", leaf_color((s, season)))], [])
      end;
  let draw = fun (t, x, y, dx, dy, season, path, d)
      : (Tree, Int, Int, Int, Int, Season, [Step], Int) ->
    case t
    | Leaf(s) => [leaf_at((s, season, x, y))]
    | Scar(b, n) =>
      [Html.node("circle",
         [Attr.create("cx", str(x)), Attr.create("cy", str(y)),
          Attr.create("r", if n <= 0 then "3" else "5"),
          Attr.create("fill", if n <= 0 then bark_color(b) else "#3e2723"),
          Attr.create("stroke", bark_color(b))],
         [])]
    | Branch(b, l, r) =>
      let limb = fun (cx, cy) : (Int, Int) ->
        Html.node("line",
          [Attr.create("x1", str(x)), Attr.create("y1", str(y)),
           Attr.create("x2", str(cx)), Attr.create("y2", str(cy)),
           Attr.create("stroke", bark_color(b)),
           Attr.create("stroke-width", str(thickness(d))),
           Attr.create("cursor", "pointer"),
           Attr.on_click(Trim(path))],
          []) in
      [limb((x - dx, y - dy)), limb((x + dx, y - dy))]
      @ draw((l, x - dx, y - dy, dx * 3 / 4, dy, season, path @ [L], d + 1))
      @ draw((r, x + dx, y - dy, dx * 3 / 4, dy, season, path @ [R], d + 1))
    end;
  let season_button = fun (s, current) : (Season, Season) ->
    let here = s == current in
    Html.button(
      [Attr.on_click(SkipTo(s)),
       Attr.style([("font-size", "0.7em"),
                   ("font-weight", if here then "bold" else "normal"),
                   ("background", if here then "#3e2723" else "#f3efe6"),
                   ("color", if here then "#fdfcf7" else "#3e2723"),
                   ("border", "1px solid #5d4037"),
                   ("border-radius", "3px")])],
      [Html.text(case s | Spring => "spr" | Summer => "sum"
                        | Fall => "fall" | Winter => "win" end)]);
  let width_px = fun m : Model -> 186 * m.scale / 100;
  let height_px = fun m : Model -> width_px(m) * frame_h(m.tree) / 260;
  let zoom_button = fun (label, z) : (String, Int) ->
    Html.button([Attr.on_click(Zoom(z)),
                 Attr.create("title",
                   if z < 0 then "smaller" else if z > 0 then "bigger"
                   else "standard size for this tree"),
                 Attr.style([("font-size", "0.9em"), ("min-width", "1.6em")])],
                [Html.text(label)]);
  let style_text = fun g : GrowthStyle ->
    case g
    | Percent(p) => (if p >= 0 then "+" else "") ++ str(p) ++ "%"
    | Constant(n) => "+" ++ str(n) ++ " leaves"
    end;
  let view = fun m : Model ->
    let Pure( g ) = eval_splice(m.growth) in
    let Pure( growth_editor ) = editor((m.growth, FixedWidth(8))) in
    let feed_button =
      case g
      | Some(Val(style)) =>
        Html.button([Attr.on_click(Feed(style)),
                     Attr.style([("font-size", "0.7em")])],
                    [Html.text("feed " ++ style_text(style))])
      | _ =>
        Html.button([Attr.style([("font-size", "0.7em")])],
                    [Html.text("feed: no growth style")])
      end
    in
    Pure(
    Html.div(
      [Attr.style([("display", "flex"), ("flex-direction", "column"),
                   ("gap", "0.2em")])],
      [Html.div([Attr.style([("display", "flex"), ("gap", "0.4em"),
                             ("align-items", "center"),
                             ("font-size", "0.7em")])],
         [Html.text("growth style"), growth_editor,
          Html.div([Attr.style([("margin-left", "auto"), ("display", "flex"),
                                ("gap", "0.1em")])],
            [zoom_button(("-", -1)), zoom_button(("0", 0)),
             zoom_button(("+", 1))])]),
       Html.node("svg",
         [Attr.create("viewBox", "0 0 260 " ++ str(frame_h(m.tree))),
          Attr.width(str(width_px(m))),
          Attr.height(str(height_px(m)))],
         draw((m.tree, 130, frame_h(m.tree) - 20, 34, 20, m.season, [], 0))),
       Html.div([Attr.style([("display", "flex"), ("gap", "0.2em")])],
         [Html.button([Attr.on_click(Prev),
                       Attr.style([("font-size", "0.7em")])],
                      [Html.text("<")]),
          season_button((Spring, m.season)),
          season_button((Summer, m.season)),
          season_button((Fall, m.season)),
          season_button((Winter, m.season)),
          Html.button([Attr.on_click(Next),
                       Attr.style([("font-size", "0.7em")])],
                      [Html.text(">")]),
          feed_button])]));
  let expand = Functional(fun m : Model ->
    let c = count(m.tree) in
    (leaves=c.leaves, branches=c.branches, scars=c.scars, season=m.season));
  let shape = fun m : Model ->
    let w = width_px(m) / 9 + 1 in
    Block(if w < 20 then 20 else w, 3 + height_px(m) / 20)
} in
let range : {type Model = (lo=Int, hi=Int, value=Int); type Action = Int; type Expansion = Int; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let shape>>} =
  {
  type Model = (lo=Int, hi=Int, value=Int);
  type Action = Int;
  type Expansion = Int;
  let init = Pure((lo=0, hi=10, value=5));
  let update = fun m : Model -> fun v : Action ->
    Pure((lo=m.lo, hi=m.hi, value=v));
  let view = fun m : Model -> Pure(
    Html.div(
      [Attr.style([("display", "flex"), ("gap", "0.4em"),
                   ("align-items", "center"),
                   ("font-family", "var(--code-font)"),
                   ("font-size", "0.8em")])],
      [Html.input([
         Attr.type_("range"), Attr.min(string_of_int(m.lo)),
         Attr.max(string_of_int(m.hi)),
         Attr.value(string_of_int(m.value)),
         Attr.on_input(fun s -> int_of_string(s))]),
       Html.text(string_of_int(m.value))]));
  let expand = Functional(fun m : Model -> m.value);
  let shape = Inline(22)
} in
let either : {type Model = (a_label=String, b_label=String, on_a=Bool,
                a=SpliceRef, b=SpliceRef); type Action = Bool; type Expansion = ?; let init : UpdateCmd(Model); let update : Model -> Action -> UpdateCmd(Model); let view : Model -> ViewCmd(Html.T); let expand : + Functional(Model -> Expansion) + Macro(Model -> (Exp, [SpliceRef]))<<; let button; let shape>>} =
  {
  type Model = (a_label=String, b_label=String, on_a=Bool,
                a=SpliceRef, b=SpliceRef);
  type Action = Bool;
  type Expansion = ?;
  let init =
    let Pure( a ) = new_splice((AnyT, None)) in
    let Pure( b ) = new_splice((AnyT, None)) in
    Pure((a_label="a", b_label="b", on_a=true, a=a, b=b));
  let update = fun m : Model -> fun on_a : Action ->
    Pure((a_label=m.a_label, b_label=m.b_label, on_a=on_a, a=m.a, b=m.b));
  let button = fun (label, pressed, choose) : (String, Bool, Bool) ->
    Html.button(
      [Attr.on_click(choose),
       Attr.style([("font-family", "var(--code-font)"),
                   ("font-size", "0.9em"),
                   ("font-weight", if pressed then "bold" else "normal"),
                   ("background", if pressed then "#3e2723" else "#f3efe6"),
                   ("color", if pressed then "#fdfcf7" else "#3e2723"),
                   ("border", "1px solid #5d4037"),
                   ("border-radius", "3px")])],
      [Html.text(label)]);
  let view = fun m : Model ->
    let Pure( a ) = editor((m.a, FixedWidth(10))) in
    let Pure( b ) = editor((m.b, FixedWidth(10))) in
    let case_ = fun (label, pressed, choose, ed) ->
      Html.div([Attr.style([("display", "flex"), ("gap", "0.3em"),
                            ("align-items", "center"),
                            ("opacity", if pressed then "1" else "0.55")])],
               [button((label, pressed, choose)), ed]) in
    Pure(
      Html.div(
        [Attr.style([("display", "flex"), ("gap", "0.8em"),
                     ("align-items", "center"),
                     ("font-size", "0.8em")])],
        [case_((m.a_label, m.on_a, true, a)),
         case_((m.b_label, if m.on_a then false else true, false, b))]));
  let expand = Macro(fun m : Model ->
    (if m.on_a then quote_( fun a -> fun _ -> a )
     else quote_( fun _ -> fun b -> b ),
     [m.a, m.b]));
  let shape = Inline(44)
} in
let a_pct = (let u_ = range in case u_.expand | Functional(f_) => f_((lo = -50, hi = 100, value = 30)) | Macro(_) => (? : u_.Expansion) end) in
let style_a = Percent(a_pct) in
let b_leaves = (let u_ = range in case u_.expand | Functional(f_) => f_((lo=0, hi=13, value=4)) | Macro(_) => (? : u_.Expansion) end) in
let style_b = Constant(b_leaves) in
let style_selected =
  (let u_ = either in (? : u_.Expansion)) in
let (census) = (let u_ = tree in case u_.expand | Functional(f_) => f_((
  tree=Branch(Smooth, Leaf(Oak), Branch(Rough, Leaf(Maple), Leaf(Elm))),
  season=Spring,
  growth=(style_selected),
  seed=1,
  scale=100
)) | Macro(_) => (? : u_.Expansion) end) in
(census.leaves, census.branches, census.scars)|hz},
    ),
  ]);

let tests = ("Statics.LivelitsList", small @ slides);
