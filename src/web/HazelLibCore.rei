/* Hazel as a JavaScript library, its working part: HazelLib.re puts it on
   the page as window.Hazel. See HazelLibCore.re. */
open Js_of_ocaml;

let version: string;
/* The commit the build is from (BuildStamp) */
let build: string;

let js_string: string => Js.Unsafe.any;
let js_array: list(Js.Unsafe.any) => Js.Unsafe.any;
let js_object: list((string, Js.Unsafe.any)) => Js.Unsafe.any;
/* j[key] when j is an object and that is a string */
let js_field_string: (Js.Unsafe.any, string) => option(string);

/* A JS value as a Hazel value */
let of_js: Js.Unsafe.any => Language.Exp.t;

/* { errors: [string] } */
let analyze: string => Js.Unsafe.any;
/* { errors: [string], value } */
let run: string => Js.Unsafe.any;

/* A program of named modules, from a page's spec */
type program_spec = {
  preamble: string,
  modules: list((string, string)),
  tail: string,
};

/* What is missing is empty: no preamble, no modules, and () for the tail */
let program_spec_of_js: Js.Unsafe.any => program_spec;

/* A program's errors, holes and incomplete tiles, as analyzeProgram gives
   them: { ok, errors, holes, programHoles, incomplete, programIncomplete } */
let analysis_fields:
  (
    ~errors: list(Haz3lcore.ModuleProgram.error),
    ~holes: list((string, int)),
    ~program_holes: int,
    ~incomplete: list((string, int)),
    ~program_incomplete: int
  ) =>
  list((string, Js.Unsafe.any));

let analyze_program: Js.Unsafe.any => Js.Unsafe.any;
let run_program: Js.Unsafe.any => Js.Unsafe.any;
