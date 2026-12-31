open Alcotest;
open Haz3lcore;
open Web;

let apply = Test_Undo.apply;
let zipper = Test_Undo.zipper;
let edit = Test_Undo.edit;
let back: Page.Update.t = Globals(Navigate(Left));
let forward: Page.Update.t = Globals(Navigate(Right));
let go = (m, keys) => List.fold(keys, ~init=m, ~f=apply);
let program = m => Zipper.zip(Zipper.clear_buffer(zipper(m)));

let pad = (name,z) =>
  ScratchMode.Scratchpad.mk_code(~name, ~editor=CellEditor.Model.mk(Editor.Model.mk(z,~root=Exp)),());

let start = z => {
  let m = Test_Undo.mk_model();
  let editors: Editors.Model.t = Scratch({current:0,scratchpads:[pad("A",z)]});
  {...m,current:{...m.current,editors}};
};

let jump = (m, i) => {
  let pieces = Segment.ids(program(m));
  let target = List.nth_exn(pieces, i mod List.length(pieces));
  apply(m,edit(Move(Goal(TileId(target)))));
};

let same_place = (name, expected, actual) => {
  let a = Zipper.unselect(Zipper.clear_buffer(zipper(expected)));
  let b = Zipper.clear_buffer(zipper(actual));
  check(string,name,Test_Editing.printer(a),Test_Editing.printer(b));
  check(bool,name,true,Selection.is_empty(b.selection) && CaretBase.equal(a.caret,b.caret)
    && Relatives.tokens_before(a.relatives) == Relatives.tokens_before(b.relatives));
};

/* Each Back visits the place the jump left, with exactly the current program. */
let back_preserves_program = (m, expected) => {
  let returned = apply(m,back);
  check(bool,"Back preserves the program and all piece ids",true,
    Sexp.equal(Segment.sexp_of_t(program(m)),Segment.sexp_of_t(program(returned))));
  same_place("Back visits the previous caret",expected,returned);
  returned;
};

/* Retracing n jumps in either direction visits the same stops in reverse. */
let round_trip = (initial, targets) => {
  let (last,previous) = List.fold(targets, ~init=(initial,[]), ~f=((m,stops),i) => (jump(m,i),[m,...stops]));
  let first = List.fold(previous,~init=last,~f=back_preserves_program);
  let again = List.fold(targets,~init=first,~f=(m,_) => apply(m,forward));
  same_place("n Back then n Forward",last,again);
};

/* Inserting text before the old caret preserves its piece and inner offset. */
let follows_edit = (initial, width) => {
  let old = zipper(initial);
  let piece = z => Zipper.generalized_neighbor(Right,z) |> Option.value_exn |> Piece.id;
  let left = jump(initial,0);
  let changed = go(left,[edit(Move(Start)),edit(Paste(String.make(width,' ')))]);
  let returned = apply(changed,back);
  let z = zipper(returned);
  check(bool,"the edit shifted the caret",true,Relatives.tokens_before(z.relatives) > Relatives.tokens_before(old.relatives));
  check(bool,"Back follows the same piece and offset",true,Id.equal(piece(old),piece(z)) && CaretBase.equal(old.caret,z.caret));
};

let draw = {
  open QCheck.Gen;
  map3((body,targets,width) => ("let number = 42 in (" ++ body ++ ")",targets,width),
       Programs.gen({...Programs.running,size:2,stuck:true,shadows:true}),
       list_size(int_range(1,5),nat_small),int_range(1,6));
};

let describe = ((source,targets,width)) =>
  Printf.sprintf("%S, jump indices %s, prefix of %d spaces",source,QCheck.Print.list(QCheck.Print.int,targets),width);

let law = ((source,targets,width)) => {
  let initial = start(Test_Editing.parse_text(source)) |> (m => apply(m,edit(Test_Editing.move_point(~col=6,()))));
  round_trip(initial,targets);
  follows_edit(initial,width);
  true;
};

let branching = () => {
  let m = start(Test_Editing.mk_zipper("1 + num¦b§er"));
  let left = jump(m,0);
  let returned = apply(left,back);
  same_place("selection collapses at its focus",m,returned);
  let moved = apply(returned,edit(Move(End)));
  same_place("moving preserves Forward",left,apply(moved,forward));
  let branch = jump(moved,2);
  check(bool,"new jump clears Forward",true,phys_equal(branch,apply(branch,forward)));
  same_place("Back leaves out ordinary moves",moved,apply(branch,back));
};

let undo_redo = () => {
  let m = start(Test_Editing.mk_zipper("a¦bc + 1"));
  let jumped = jump(m,0);
  let edited = go(jumped,[edit(Move(End)),Test_Undo.insert("2")]);
  let restored = go(edited,[Test_Undo.undo,Test_Undo.redo,back]);
  check(string,"edits survive Back", "a¦bc + 12",Test_Editing.printer(zipper(restored)));
  check(bool,"Back leaves both edit stacks alone",true,
    Test_Undo.undo_len(restored) == 1 && Test_Undo.redo_len(restored) == 0);
  let undone = apply(restored,Test_Undo.undo);
  check(string,"Undo reverses typing", "abc + 1¦", Test_Editing.printer(zipper(undone)));
};

let slides = TestStore.with_clean_store(() => {
  let m = start(Test_Editing.mk_zipper("a¦bc"));
  let pads = List.map(["a¦bc","d¦ef","g¦hi"], ~f=s => pad(s,Test_Editing.mk_zipper(s)));
  let scratch = (current, scratchpads) => Editors.Model.Scratch({current,scratchpads});
  let m = {...m,current:{...m.current,editors:scratch(0,pads)}};
  let past = go(m,[Test_SaveLeft.slide(1),Test_SaveLeft.slide(2)]);
  let returned = apply(past,back);
  same_place("Back switches slides",apply(m,Test_SaveLeft.slide(1)),returned);
  same_place("Forward returns to the slide",past,apply(returned,forward));
  let remaining = List.filteri(pads,~f=(i,_)=>i!=1);
  let deleted = {...past,current:{...past.current,editors:scratch(1,remaining)}};
  same_place("a deleted slide is passed over",m,apply(deleted,back));
});

let cells = () => {
  let spec = CodeExercise.blank_spec(~title="t",~module_name="t",~point_distribution={test_validation:10,mutation_testing:40,impl_grading:50},~required_tests=0,~provided_tests=0,~num_wrong_impls=0);
  let spec = {...spec,prelude:Test_Editing.mk_zipper("1¦"),your_impl:Test_Editing.mk_zipper("ab¦c")};
  let m = Test_Undo.mk_model();
  let ex = CodeExerciseMode.Model.of_spec(~settings=m.current.globals.settings,~instructor_mode=false,spec);
  let editors: Editors.Model.t = Exercises({current:0,exercises:[Code(ex)]});
  let cell = pos => Editors.Selection.Exercises(Code(Cell(pos,MainEditor)));
  let m = {...m,current:{...m.current,editors,selection:cell(YourImpl)}};
  let target = List.hd_exn(Segment.ids(Zipper.zip(spec.prelude)));
  let jumped = apply(m,Globals(JumpToTile(target)));
  let expect = (pos,m: History.Model.t) =>
    check(bool,"active exercise cell",true,Poly.equal(m.current.selection,cell(pos)));
  expect(Prelude,jumped);
  let returned = apply(jumped,back);
  expect(YourImpl,returned);
  same_place("previous cell caret",m,returned);
  expect(Prelude,apply(returned,forward));
};

let nearest = () => {
  let original = Test_Editing.mk_zipper("1 ¦  + 2");
  let away = jump(start(original),0);
  let deleted = go(away, [edit(Move(Start)), edit(Move(Local(Right,ByToken))),edit(Move(Local(Right,ByToken))),edit(Destruct(Local(Right,ByToken)))]);
  check(string,"deleting the right space", "1 ¦ + 2",Test_Editing.printer(zipper(deleted)));
  let returned = apply(apply(deleted,edit(Move(End))),back);
  same_place("Back lands after the surviving left space",deleted,returned);
};

let bounded = () => {
  let m = start(Test_Editing.mk_zipper("ab¦c + 1"));
  let repeat = (n,f,m) => List.fold(List.range(0,n),~init=m,~f=f);
  let jumped = repeat(51,(m,i) => jump(m,i),m);
  let previous = repeat(50,(m,_) => apply(m,back),jumped);
  same_place("the first stop was dropped",jump(m,0),previous);
  check(bool,"the 51st Back does nothing",true,phys_equal(previous,apply(previous,back)));
};

let tests = ("Jump history", [
 test_case("nearest surviving neighbour",`Quick,nearest),
 test_case("bounded at fifty",`Quick,bounded),
 test_case("branch from a selected token",`Quick,branching),
 test_case("independent undo and redo",`Quick,undo_redo),
 test_case("skip a deleted slide",`Quick,slides),
 test_case("a problem in another exercise cell",`Quick,cells),
 ...QuickAndSlow.law(~quick=3,~count=60,"Return after jumps and edits",QCheck.make(~print=describe,draw),law)
]);
