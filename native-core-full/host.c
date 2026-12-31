#include <JavaScriptCore/JavaScript.h>
#include <unicode/ustring.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <stdio.h>
#include <stdlib.h>

static JSGlobalContextRef ctx;
static JSObjectRef handle;

CAMLprim value hazel_strings_init(value program) {
  CAMLparam1(program);
  ctx = JSGlobalContextCreate(NULL);
  JSStringRef code = JSStringCreateWithUTF8CString(String_val(program));
  JSValueRef error = NULL;
  JSValueRef fn = JSEvaluateScript(ctx, code, NULL, NULL, 1, &error);
  JSStringRelease(code);
  if (error || !fn) caml_failwith("JavaScriptCore initialization");
  handle = JSValueToObject(ctx, fn, NULL);
  JSValueProtect(ctx, handle);
  CAMLreturn(Val_unit);
}

/* Preserve embedded zeroes in both directions. */
static JSValueRef argument(value s) {
  int32_t len = caml_string_length(s), units;
  UErrorCode status = U_ZERO_ERROR;
  UChar *buf = malloc((len+1) * sizeof(UChar));
  if (!buf) caml_raise_out_of_memory();
  u_strFromUTF8WithSub(buf, len+1, &units, String_val(s), len, 0xfffd, NULL, &status);
  if (U_FAILURE(status)) {
    free(buf);
    caml_failwith("UTF-8 conversion");
  }
  JSStringRef js = JSStringCreateWithCharacters(buf, units);
  free(buf);
  JSValueRef v = JSValueMakeString(ctx, js);
  JSStringRelease(js);
  return v;
}

CAMLprim value hazel_string_call(value op, value x, value y, value z) {
  CAMLparam4(op,x,y,z);
  CAMLlocal1(result);
  JSValueRef args[] = {argument(op),argument(x),argument(y),argument(z)};
  JSValueRef error = NULL;
  JSValueRef v = JSObjectCallAsFunction(ctx, handle, NULL, 4, args, &error);
  if (error || !v) caml_failwith("JavaScriptCore operation failed");
  JSStringRef s = JSValueToStringCopy(ctx,v,NULL);
  size_t size = JSStringGetMaximumUTF8CStringSize(s);
  char *buf = malloc(size);
  if (!buf) caml_raise_out_of_memory();
  size_t bytes = JSStringGetUTF8CString(s,buf,size);
  JSStringRelease(s);
  if (!bytes) {
    free(buf);
    caml_failwith("JavaScriptCore UTF-8 conversion");
  }
  result = caml_alloc_initialized_string(bytes-1,buf);
  free(buf);
  CAMLreturn(result);
}

/* Libraries with both views and models register browser globals at link
   startup. Count these reads. Once the runner starts, a browser operation
   aborts the experiment, even if a test catches all OCaml exceptions. */
static int started, registrations;
CAMLprim value hazel_no_browser(value unit) {
  fprintf(stderr, "Browser primitives at module initialization: %d\n", registrations);
  started = 1;
  return Val_unit;
}
#define REGISTER(name) CAMLprim value name(value ignored, ...) { \
  if (started) { fprintf(stderr, "UNSUPPORTED %s\n", #name); exit(87); } \
  registrations++; return Val_unit; }
REGISTER(caml_pure_js_expr)
REGISTER(caml_js_pure_expr)
REGISTER(caml_js_from_string)
REGISTER(caml_js_to_bool)
REGISTER(caml_js_equals)
REGISTER(caml_js_strict_equals)
REGISTER(caml_js_typeof)
/* Js_of_ocaml.Js registers a printer that asks if any OCaml exception
   is an instance of JavaScript Error. Native exceptions never are. */
CAMLprim value caml_js_instanceof(value e, value constructor) {
  if (started && !(Is_block(e) &&
       (Tag_val(e) == Object_tag ||
        (Tag_val(e) == 0 && Wosize_val(e) && Is_block(Field(e,0))
         && Tag_val(Field(e,0)) == Object_tag)))) {
    fprintf(stderr, "UNSUPPORTED caml_js_instanceof\n");
    exit(87);
  }
  if (!started) registrations++;
  return Val_false;
}
REGISTER(caml_js_from_array)
REGISTER(caml_js_wrap_meth_callback)
REGISTER(caml_js_expr)
REGISTER(caml_js_get)
REGISTER(caml_js_set)
REGISTER(caml_js_eval_string)
REGISTER(caml_js_new)
REGISTER(caml_js_fun_call)
REGISTER(caml_js_meth_call)
REGISTER(caml_js_object)
REGISTER(caml_jsstring_of_string)
REGISTER(caml_js_from_bool)
REGISTER(caml_js_from_float)
REGISTER(caml_js_wrap_callback)
REGISTER(caml_js_wrap_callback_strict)
REGISTER(caml_js_wrap_callback_unsafe)
REGISTER(caml_jsbytes_of_string)
REGISTER(caml_js_call)
REGISTER(caml_js_get_console)
REGISTER(caml_js_wrap_meth_callback_unsafe)
REGISTER(caml_js_wrap_meth_callback_strict)
REGISTER(caml_js_wrap_callback_arguments)
REGISTER(caml_js_wrap_meth_callback_arguments)
REGISTER(caml_js_delete)
REGISTER(caml_js_var)
REGISTER(caml_js_error_option_of_exception)
REGISTER(caml_js_error_of_exception)
REGISTER(caml_jsoo_runtime_value)
REGISTER(caml_list_of_js_array)
REGISTER(caml_list_to_js_array)

#define EMPTY(name, expr) CAMLprim value name(value ignored, ...) { \
  if (started) { fprintf(stderr, "UNSUPPORTED %s\n", #name); exit(87); } \
  registrations++; return expr; }
EMPTY(caml_string_of_jsstring, caml_copy_string(""))
EMPTY(caml_string_of_jsbytes, caml_copy_string(""))
EMPTY(caml_js_to_byte_string, caml_copy_string(""))
EMPTY(caml_js_to_string, caml_copy_string(""))
EMPTY(caml_js_to_array, Atom(0))
EMPTY(caml_js_to_float, caml_copy_double(0.0))

/* Single-domain OCaml 5.4 diagnostic. Only use these numbers to select
   buckets. A live object is checked by physical equality on every hit.
   Reject the run if anything relocates the major heap. */
#include <caml/minor_gc.h>
CAMLextern atomic_uintnat caml_compactions_count;
CAMLprim value hazel_minor_epoch(value unit) {
  if (atomic_load(&caml_compactions_count)) {
    fprintf(stderr, "UNSUPPORTED major heap compaction\n");
    exit(87);
  }
  return Val_long(atomic_load(&caml_minor_collections_count));
}

CAMLprim value hazel_bucket(value key) {
  intnat index = ((uintnat)key) >> 3;
  return Val_long(Is_block_and_young(key) ? -index : index);
}
