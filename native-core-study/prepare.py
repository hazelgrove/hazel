"""Make stand-alone executables from e7f1fdc60b, outside Hazel's build."""
from pathlib import Path
from subprocess import check_output
import os, re, shutil

tmp = Path(os.environ['TMPDIR'])
study = Path(__file__).parent
root = tmp / 'slice'
root.mkdir(exist_ok=True)
shutil.copytree("src/ppx_fuse_fun", root/"fuse", dirs_exist_ok=True)
(root/'dune-project').write_text('(lang dune 3.17)\n(using menhir 2.0)\n')

def part(file, *ranges):
    lines = Path('src', file).read_text().splitlines(True)
    return ''.join(''.join(lines[start-1:end]) for start,end in ranges)

def declarations(text):
    return re.sub(r'\[@deriving .*?\]', '[@deriving sexp]', text)

def sources(out):
    # The generator attributes are inert without the qcheck ppx.
    ast = part('menhirParser/AST.re', (1,83), (384,395), (435,663))
    (out/'AST.re').write_text(declarations(ast))
    atom = part('language/term/Atom.re', (24,33), (134,176), (265,277))
    (out/'Atom.re').write_text(declarations(atom))
    (out/'InvalidOperationError.re').write_text(declarations(
        Path('src/language/term/InvalidOperationError.re').read_text()))
    for file in ['menhirParser/Parser.mly', 'menhirParser/Lexer.mll',
                 'language/builtins/HazelFloat.re', 'language/dynamics/evaluation/Trampoline.re', 'util/FloatUtil.re', 'util/OptUtil.re']:
        shutil.copy('src/' + file, out)
    (out/'Ids.re').write_text(part('util/Id.re', (60,134), (136,147), (190,190)))
    (out/'Lanes.re').write_text(part('language/term/TypHash.re', (32,60)))
    base = Path('src/language/grammar/BaseAtom.re').read_text()
    drv = next(Path('src/language').rglob('DrvSort.re')).read_text().split('let to_string =')[1]
    names = sorted(re.findall(r'=> "(\w+)"', base)) + ['Void']
    names += re.findall(r'=> "(\w+)"', drv.split('let to_string_short')[0])
    (out/'BaseAtom.ml').write_text('let base_typs = [' + ';'.join('"'+n+'"' for n in names) +
        ']\nlet typ_term_of name = Option.some_if (List.mem base_typs name ~equal:String.equal) ()\n')
    token = part('language/grammar/Token.re', (5,5), (8,28), (34,85), (105,289),
                 (310,661))
    token = token.replace('let is_arbitary_float =', 'let float_shape = is_float;\nlet is_arbitary_float =')
    if out.name == 'native':
        # Bind the seven Unicode patterns to their named hand classifiers.
        for name, index in [('is_potential_operand',0),('is_potential_operator',1),
                            ('begins_with_potential_operator',2),('is_livelit',3),
                            ('var_regexp',4),('unqualified_var_regexp',5),
                            ('capitalized_name_regexp',6)]:
            start = token.index('let '+name+' =')
            pos = token.index('unicode_regexp(',start) + len('unicode_regexp(')
            token = token[:pos]+str(index)+', '+token[pos:]
    (out/'Token.re').write_text(token + (study/'checks.re').read_text())
    (out/'Language.ml').write_text('''module Token = Token
module Atom = Atom
module InvalidOperationError = InvalidOperationError
module BaseAtom = BaseAtom
module ProjectorKind = struct
  let of_name_opt _ = failwith "outside raw_token"
  let is_refractor _ = failwith "outside raw_token"
end
''')
    (out/'Util.ml').write_text('module StringUtil = StringUtil\n')
    for file in study.glob('*.ml'):
        shutil.copy(file, out)

def platform(out, native):
    if native:
        shutil.copytree(tmp/'corvus/src', out/'corvus', dirs_exist_ok=True)
        dune = out/'corvus/dune'
        dune.write_text(dune.read_text().replace('(public_name corvus-regex-ecma262)', ''))
        (out/'ecma/dune').parent.mkdir(exist_ok=True)
        for file in (tmp/'ecma/lib').glob('*.ml*'):
            shutil.copy(file, out/"ecma")
        (out/'ecma/dune').write_text('(library (name ecma_regex))\n')
        unicode = part('util/Unicode.re', (26,187)) + '''
let segmented = s =>
  Uuseg_string.fold_utf_8(`Grapheme_cluster, (acc, c) => [c, ...acc], [], s)
  |> List.rev |> Array.of_list;
''' + part('util/Unicode.re', (229,364))
        strings = (study/'native.re').read_text() + part('util/StringUtil.re', (70,92), (118,120), (178,186))
        strings = part('util/StringUtil.re', (1,13), (133,140)) + strings
        hazel = 'let graphemes = Unicode.to_array;\nlet utf16_length = Backend.units;\n'
        hazel += part('util/HazelString.re', (35,61)) + (study/'open.re').read_text()
        shutil.copy(study/'backend.ml.in', out/'Backend.ml')
        shutil.copy(study/'hand.ml.in', out/'Hand.ml')
        shutil.copy(study/"memo.ml.in", out/"Memo.ml")
    else:
        unicode = Path('src/util/Unicode.re').read_text()
        shutil.copy(study/"jsmemo.ml.in", out/"Memo.ml")
        shutil.copy("src/language/term/ObjectTable.re", out)
        shutil.copy("src/util/PhysMemo.re", out)
        strings = Path('src/util/StringUtil.re').read_text()
        hazel = Path('src/util/HazelString.re').read_text()
    for name, text in [('Unicode',unicode), ('StringUtil',strings), ('HazelString',hazel)]:
        (out/(name+'.re')).write_text(text)

def make(target):
    out = root/target
    out.mkdir(exist_ok=True)
    sources(out)
    platform(out, target == 'native')
    extra, mode, deps = '', 'exe', 'uuseg ecma_regex corvus_regex_ecma262'
    if target == 'js':
        mode, deps = 'js', 'js_of_ocaml'
        shutil.copy('src/util/basement_stubs.js', out)
        extra = '(js_of_ocaml (javascript_files basement_stubs.js))'
    if target == 'wasm':
        mode, deps = 'wasm', 'js_of_ocaml'
        wat = check_output(['git','show','1138592946:src/util/basement_stubs.wat'])
        (out/'basement_stubs.wat').write_bytes(wat)
        extra = '''(wasm_of_ocaml (wasm_files basement_stubs.wat)
          (compilation_mode whole_program) (flags (:standard -w no-overriding-primitive)))'''
    (out/'dune').write_text(f'''(ocamllex Lexer)
(menhir (modules Parser) (flags --strict))
(executable (name main) (modes {mode}) (libraries core bignum unix re uuidm {deps})
 (flags (:standard -open Core))
 (preprocess (pps ppx_sexp_conv ppx_fuse_fun js_of_ocaml-ppx))
 {extra})
''')

for target in ['native','js','wasm']:
    make(target)
