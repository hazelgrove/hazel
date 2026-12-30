open Alcotest;
open Language;

let read_and_written = ty => Part.to_typ(Part.of_typ(ty));

/* By the equality that statics has. */
let typ = ctx =>
  testable(
    Fmt.using(Typ.pretty_print, Fmt.string),
    Typ.equal_up_to_aliases(ctx),
  );

/* Each type that is written in these, where it is written, as read. */
let programs = [
  "type T(a, b) = (a, l=[b], (?), ?) in
   type R = (x = Int, y = [R..x]) in
   type L(a) = + Nil + Cons(a, L(a)) in
   (fun x -> x : T(L(Int), R) -> poly a -> T(a, _)(Bool))",
  "type S = { type T; type F(a); type U = F(T); let x : T;
              module N : { type V = [T]; type T = V; type W; let y : (V, T) }; let z : N.T;
              module K : { type T; let w : (N.W, T) } } in
   module A : S = ? in
   (A.x : A.T, A.N.y : (A.N.V, A.F(Int)), ? : S..N)",
  "type D = { let start : Int; ? } in
   type P = { type T; let t : T } in
   let f : D -> poly a -> Int -> P = ? in
   module A = { let start = 1; let more = 2 } in
   (? : f(A)@<[Int]>(3).T, ? : f((A : D))@<Bool>(3).T)",
  "type R = { type T; let x : T; module Next : R } in
   module A : R = ? in (A.Next.x : A.Next.T)",
  "fun (a : { type T; let ? : Int }) -> fun (b : { type ?; let x : Int }) -> 1",
];

let types_of = (program: string): list((Ctx.t, Typ.t)) =>
  Test_Statics_Prelude.statics_unchecked(
    Test_Statics_Prelude.parse_exp(program),
  )
  |> Id.Map.data
  |> List.filter_map(~f=(info: Info.t) =>
       switch (info) {
       | InfoTyp({ ctx, user_term, _ }) =>
         switch (user_term.term) {
         /* Arguments, and no type. */
         | TypTuple(_)
         | Deferral => None
         | _ => Some((ctx, TypeDecl.read(~any_kind=true, ctx, user_term)))
         }
       | InfoExp({ ctx, syn_ty, _ }) => Some((ctx, syn_ty))
       | _ => None
       }
     );

let in_programs = () =>
  List.iter(programs, ~f=program =>
    List.iter(types_of(program), ~f=((ctx, ty)) =>
      check(typ(ctx), program, ty, read_and_written(ty))
    )
  );

/* What nobody has closed has members that are not known, and is no
   exception. */
let never_raises = () => {
  let ty = Test_Statics_Prelude.parse_typ("[{ type T; let x : T }]");
  check(
    typ(Ctx.empty),
    "an open signature",
    Test_Statics_Prelude.parse_typ("[{ ? }]") |> TypeDecl.close(Ctx.empty),
    read_and_written(ty),
  );
};

let tests = (
  "Types that have been read",
  [
    test_case("in programs", `Quick, in_programs),
    test_case("a signature that is not closed", `Quick, never_raises),
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(
        ~name="any type",
        ~count=100,
        QCheck_Util.arb_typ_full(~fuel=2, ~size=5, ()),
        ty => {
          let ty = TypeDecl.read(~any_kind=true, Ctx.empty, ty);
          Typ.equal_up_to_aliases(Ctx.empty, ty, read_and_written(ty));
        },
      ),
    ),
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(
        ~name="one object in many places is read once",
        ~count=30,
        QCheck_Util.arb_shared_typ(~steps=40),
        steps => {
          ignore(read_and_written(QCheck_Util.shared_typ(steps)));
          true;
        },
      ),
    ),
  ],
);
