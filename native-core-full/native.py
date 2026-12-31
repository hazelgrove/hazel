"""Build a separate native project. Leave all tests in the main runner."""
from pathlib import Path
import filecmp, os, re, shutil

root = Path(os.environ["TMPDIR"]) / "native"
here = Path(__file__).parent
root.mkdir(exist_ok=True)
def refresh(source, target):
    if not os.path.exists(target) or not filecmp.cmp(source, target, shallow=False):
        shutil.copy2(source, target)
    return target

(root/"dune-project").write_text("(lang dune 3.17)\n(using menhir 2.0)\n")
for src in ["src/util", "src/language", "src/menhirParser", "src/haz3lcore", "src/ppx_fuse_fun", "src/docslides", "src/tutorialslides", "src/b2t2", "hazel-programs"]:
    shutil.copytree(src, root/src, dirs_exist_ok=True, copy_function=refresh)

def edit(file, first, after, text):
    p = root/file
    s = p.read_text()
    start = s.index(first)
    stop = s.index(after, start) if after else len(s)
    p.write_text(s[:start]+text+'\n'+s[stop:])

def replace(file, old, new):
    p = root/file
    source = p.read_text()
    assert old in source, old
    p.write_text(source.replace(old, new))

def adapter(file, text):
    path = root/file
    if not path.exists() or path.read_text() != text:
        path.write_text(text)

u = 'src/util/'
shutil.copy(here/'host.c', root/u)
shutil.copy(here/'strings.ml.in', root/u/'HostStrings.ml')
shutil.copy(here/'identity.ml.in', root/u/'Identity.ml')
replace(u+'dune', '  csv)', '''  csv re unix)
 (foreign_stubs (language c) (names host) (flags :standard -I/usr/include/webkitgtk-4.1))
 (c_library_flags -ljavascriptcoregtk-4.1 -licuuc)''')
replace(u+'Util.re', 'module Aba =', 'module Identity = Identity;\nmodule HostStrings = HostStrings;\nmodule Aba =')
adapter(u+'PhysMemo.re','''include Identity;
let find_or_add = (table, key, ~compute) => lookup(table, key, compute);
''')
adapter('src/language/term/ObjectTable.re','''include Util.Identity;
let available = true;
let find_or_add = lookup;
''')
edit(u+'JsUtil.re', 'let timestamp =', 'let print_timestamp', '''let timestamp = () => UnixLabels.gettimeofday() *. 1000.;
let precise_timestamp = timestamp;''')
edit(u+'Unicode.re','let segmenter_src =','let ascii_chars', '''
let segmented = s => HostStrings.unary("clusters",s) |> HostStrings.strings |> Array.of_list;
''')
edit(u+'Unicode.re','let normalize_nfc =','/* NFC-normalize','''
let normalize_nfc = s => is_simple_ascii(s) ? s : HostStrings.unary("normalize", s);
''')
for f in [u+'StringUtil.re', u+'StringUtil.rei']:
    replace(f, 'type regexp = Js_of_ocaml.Regexp.regexp;', 'type regexp = Re.re;')
    replace(f, 'type unicode_regexp = Js_of_ocaml.Js.t(Js_of_ocaml.Js.regExp);',
            'type unicode_regexp = string;')
byte = (here.parent/'native-core-study/native.re').read_text().split('let unicode_regexp')[0]
edit(u+'StringUtil.re','let regexp:', 'let num_linebreaks', byte+'''
type unicode_regexp = string;
let unicode_regexp = (~global=false, src) => {
  if (global) {failwith("unexpected global predicate");};
  src;
};
let unicode_match = (r,s) => Bool.of_string(HostStrings.call("test",r,s,""));
let plain_split = (s,sep) => String.Search_pattern.split_on(String.Search_pattern.create(sep), s);
let plain_search = (needle, s, idx) =>
  String.substr_index(s, ~pos=idx, ~pattern=needle) |> Option.value(~default=(-1));
''')
edit(u+'StringUtil.re','let compress =','let sanitize_filename', '''
let compress = HostStrings.unary("encode");
let decompress = HostStrings.unary("decode");
''')
hs = u+'HazelString.re'
edit(hs,'let utf16_length =','/* Index of', 'let utf16_length = s => Int.of_string(HostStrings.unary("length",s));')
edit(hs,'let uppercase =','let map_first_grapheme', '''
let uppercase = HostStrings.unary("upper");
let lowercase = HostStrings.unary("lower");
''')
edit(hs,'let trim =','/* Like String.escaped', 'let trim = HostStrings.unary("trim");')
edit(hs,'let compile =',None, '''
let matches = (src,s) => Option.map(HostStrings.regex("matches",src,s,""), ~f=Bool.of_string);
let replace = HostStrings.regex("replace");
let split = (sep,s) => String.is_empty(sep) ? Unicode.to_list(s)
  : HostStrings.strings(HostStrings.call("split",s,sep,""));
let search = (src,s,start) => {
  let+ offset = HostStrings.regex("search",src,s,Int.to_string(utf16_of_grapheme(s,start)));
  let n = Int.of_string(offset);
  n < 0 ? (-1) : grapheme_of_utf16(s,n);
};
''')

# Test module closure, retaining each selected group's registration order.
paths = {f.stem:f for f in Path('test').rglob('*.re')}
def read(module):
    text = paths[module].read_text()
    # Helpers used by the two runners. Leave their unrelated Web suites out.
    if module == 'Test_Editing':
        return text[:text.index('let basic_tests')] + text[text.index('let find_tiles_by_label'):text.index('let remold_sort_tests')]
    if module == 'Test_TypWalk':
        return 'open Alcotest;\n' + text[text.index('let at_once ='):text.index('/* `rec L ->')]
    if module == 'Test_FastParseCorpus':
        return text[:text.index('/* a slide')]
    if module == 'Test_Evaluator':
        for name in ('StepSubstitution','StepperBase','TheoremExercise'):
            text = text.replace('    Test_'+name+'.tests,','')
    return text

def dependencies(module):
    source = re.sub(r'/\*.*?\*/|//[^\n]*','',read(module),flags=re.S)
    return set(re.findall(r'\b[A-Z]\w*\b',source)) & paths.keys()

def closure(modules):
    reached = set(modules)
    todo = list(modules)
    while todo:
        extra = dependencies(todo.pop()) - reached
        reached |= extra
        todo.extend(extra)
    return reached

groups = ['Test_Statics','Test_Evaluator','Test_Elaboration']
selected = closure(groups+['SuiteRunner'])
(root/'test').mkdir(exist_ok=True)
for name in sorted(selected):
    adapter('test/'+name+'.re', read(name))
    intf = paths[name].with_suffix('.rei')
    if intf.is_file():
        refresh(intf, root/'test'/intf.name)
    print(paths[name])
edit('test/SuiteRunner.re','let cpu_seconds =','/* Keep bench', 'let cpu_seconds = Stdlib.Sys.time;')
if 'FinalOps' in selected:
    edit('test/FinalOps.re','let bad_pattern =','let outside_domain','''
let bad_pattern = src => {
  let rejected = flags => Bool.of_string(Util.HostStrings.call("reject",src,flags,""));
  rejected("u") && rejected("");
};''')
runner = Path('test/haz3ltest.re').read_text().split('let suites =')[0]
adapter('test/cut.re', '''Util.HostStrings.guard();
'''+runner+'''
let groups = [
  ("statics", Test_Statics.tests),
  ("elaboration", Test_Elaboration.tests),
  ("evaluator", Test_Evaluator.tests),
];
Option.iter(Stdlib.Sys.getenv_opt("HAZEL_MANIFEST"), ~f=file =>
  Stdlib.Out_channel.with_open_text(file, out =>
    List.iter(groups, ~f=((group, suites)) =>
      List.iter(suites, ~f=((name, cases)) =>
        Stdlib.Printf.fprintf(out, "%s\\t%s\\t%d\\n", group, name, List.length(cases))
      )
    )
  )
);
let suites = SuiteRunner.prepare(List.concat_map(groups, ~f=snd));
SuiteRunner.run(suites);
''')
(root/'bench').mkdir(exist_ok=True)
for f in ['sameResults.re','sameResults.rei','editorWork.re','editorWork.rei']:
    refresh('bench/'+f,root/'bench'/f)
adapter('bench/dune',Path('bench/dune').read_text().split('(executable')[0])
adapter('test/dune','''(executable (name cut)
 (modules cut '''+' '.join(sorted(selected))+''')
 (flags (:standard -open Core))
 (libraries core haz3lcore docslides tutorialslides b2t2 sameResults editorWork menhirParser alcotest cmdliner junit_alcotest bisect_ppx.runtime str)
 (preprocess (pps ppx_fuse_fun ppx_deriving.show ppx_sexp_conv ppx_yojson_conv)))
''')
