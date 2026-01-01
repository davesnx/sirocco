#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <string.h>
#include <stdlib.h>
#include <stdio.h>

#ifdef __APPLE__
#include <JavaScriptCore/JavaScriptCore.h>
#else
/* Linux: WebKitGTK only exposes GLib API in headers, declare C API manually */
typedef const void* JSContextRef;
typedef const void* JSGlobalContextRef;
typedef const void* JSValueRef;
typedef void* JSObjectRef;
typedef void* JSStringRef;
typedef void* JSClassRef;

extern JSStringRef JSStringCreateWithUTF8CString(const char* string);
extern void JSStringRelease(JSStringRef string);
extern size_t JSStringGetLength(JSStringRef string);
extern size_t JSStringGetMaximumUTF8CStringSize(JSStringRef string);
extern size_t JSStringGetUTF8CString(JSStringRef string, char* buffer, size_t bufferSize);

extern JSGlobalContextRef JSGlobalContextCreate(JSClassRef globalObjectClass);
extern void JSGlobalContextRelease(JSGlobalContextRef ctx);
extern JSObjectRef JSContextGetGlobalObject(JSContextRef ctx);

/* These return _Bool (1 byte) on Linux, not int - ABI mismatch causes garbage reads */
extern _Bool JSValueIsUndefined(JSContextRef ctx, JSValueRef value);
extern _Bool JSValueIsNull(JSContextRef ctx, JSValueRef value);
extern _Bool JSValueIsBoolean(JSContextRef ctx, JSValueRef value);
extern _Bool JSValueIsNumber(JSContextRef ctx, JSValueRef value);
extern _Bool JSValueIsString(JSContextRef ctx, JSValueRef value);
extern _Bool JSValueIsObject(JSContextRef ctx, JSValueRef value);
extern _Bool JSValueIsArray(JSContextRef ctx, JSValueRef value);
extern _Bool JSValueToBoolean(JSContextRef ctx, JSValueRef value);
extern double JSValueToNumber(JSContextRef ctx, JSValueRef value, JSValueRef* exception);
extern JSStringRef JSValueToStringCopy(JSContextRef ctx, JSValueRef value, JSValueRef* exception);

extern JSValueRef JSValueMakeUndefined(JSContextRef ctx);
extern JSValueRef JSValueMakeNull(JSContextRef ctx);
extern JSValueRef JSValueMakeBoolean(JSContextRef ctx, int boolean);
extern JSValueRef JSValueMakeNumber(JSContextRef ctx, double number);
extern JSValueRef JSValueMakeString(JSContextRef ctx, JSStringRef string);

extern void JSValueProtect(JSContextRef ctx, JSValueRef value);
extern void JSValueUnprotect(JSContextRef ctx, JSValueRef value);

extern JSObjectRef JSObjectMake(JSContextRef ctx, JSClassRef jsClass, void* data);
extern JSValueRef JSObjectGetProperty(JSContextRef ctx, JSObjectRef object, JSStringRef propertyName, JSValueRef* exception);
extern void JSObjectSetProperty(JSContextRef ctx, JSObjectRef object, JSStringRef propertyName, JSValueRef value, unsigned int attributes, JSValueRef* exception);
extern int JSObjectHasProperty(JSContextRef ctx, JSObjectRef object, JSStringRef propertyName);
extern JSValueRef JSObjectGetPropertyAtIndex(JSContextRef ctx, JSObjectRef object, unsigned int propertyIndex, JSValueRef* exception);
extern void JSObjectSetPropertyAtIndex(JSContextRef ctx, JSObjectRef object, unsigned int propertyIndex, JSValueRef value, JSValueRef* exception);
extern int JSObjectIsFunction(JSContextRef ctx, JSObjectRef object);
extern JSObjectRef JSObjectMakeArray(JSContextRef ctx, size_t argumentCount, const JSValueRef arguments[], JSValueRef* exception);
extern JSObjectRef JSObjectMakeDeferredPromise(JSContextRef ctx, JSObjectRef* resolve, JSObjectRef* reject, JSValueRef* exception);

typedef JSValueRef (*JSObjectCallAsFunctionCallback)(JSContextRef ctx, JSObjectRef function, JSObjectRef thisObject, size_t argumentCount, const JSValueRef arguments[], JSValueRef* exception);
extern JSObjectRef JSObjectMakeFunctionWithCallback(JSContextRef ctx, JSStringRef name, JSObjectCallAsFunctionCallback callAsFunction);
extern JSValueRef JSObjectCallAsFunction(JSContextRef ctx, JSObjectRef object, JSObjectRef thisObject, size_t argumentCount, const JSValueRef arguments[], JSValueRef* exception);

extern JSValueRef JSEvaluateScript(JSContextRef ctx, JSStringRef script, JSObjectRef thisObject, JSStringRef sourceURL, int startingLineNumber, JSValueRef* exception);
#endif

#define Ctx_val(v) ((JSContextRef)Nativeint_val(v))
#define Val_ctx(p) caml_copy_nativeint((intnat)(p))
#define Value_val(v) ((JSValueRef)Nativeint_val(v))
#define Val_value(p) caml_copy_nativeint((intnat)(p))
#define Object_val(v) ((JSObjectRef)Nativeint_val(v))
#define Val_object(p) caml_copy_nativeint((intnat)(p))
#define String_val_jsc(v) ((JSStringRef)Nativeint_val(v))
#define Val_string_jsc(p) caml_copy_nativeint((intnat)(p))

CAMLprim value caml_jsc_string_create_utf8(value str) {
    CAMLparam1(str);
    JSStringRef js_str = JSStringCreateWithUTF8CString(String_val(str));
    CAMLreturn(Val_string_jsc(js_str));
}

CAMLprim value caml_jsc_string_release(value js_str) {
    JSStringRelease(String_val_jsc(js_str));
    return Val_unit;
}

CAMLprim value caml_jsc_string_get_length(value js_str) {
    return Val_int(JSStringGetLength(String_val_jsc(js_str)));
}

CAMLprim value caml_jsc_string_to_ocaml(value js_str) {
    CAMLparam1(js_str);
    CAMLlocal1(result);

    JSStringRef str = String_val_jsc(js_str);
    size_t max_size = JSStringGetMaximumUTF8CStringSize(str);

    if (max_size <= 256) {
        char buf[256];
        size_t actual = JSStringGetUTF8CString(str, buf, 256);
        result = caml_alloc_string(actual > 0 ? actual - 1 : 0);
        memcpy(Bytes_val(result), buf, actual > 0 ? actual - 1 : 0);
    } else {
        char* buf = malloc(max_size);
        if (!buf) caml_raise_out_of_memory();
        size_t actual = JSStringGetUTF8CString(str, buf, max_size);
        result = caml_alloc_string(actual > 0 ? actual - 1 : 0);
        memcpy(Bytes_val(result), buf, actual > 0 ? actual - 1 : 0);
        free(buf);
    }

    CAMLreturn(result);
}

CAMLprim value caml_jsc_global_context_create(value unit) {
    (void)unit;
    JSGlobalContextRef ctx = JSGlobalContextCreate(NULL);
    return Val_ctx(ctx);
}

CAMLprim value caml_jsc_global_context_release(value ctx) {
    JSGlobalContextRelease((JSGlobalContextRef)Ctx_val(ctx));
    return Val_unit;
}

CAMLprim value caml_jsc_context_get_global_object(value ctx) {
    return Val_object(JSContextGetGlobalObject(Ctx_val(ctx)));
}

CAMLprim value caml_jsc_value_is_undefined(value ctx, value v) {
    return Val_bool(JSValueIsUndefined(Ctx_val(ctx), Value_val(v)));
}

CAMLprim value caml_jsc_value_is_null(value ctx, value v) {
    return Val_bool(JSValueIsNull(Ctx_val(ctx), Value_val(v)));
}

CAMLprim value caml_jsc_value_is_boolean(value ctx, value v) {
    return Val_bool(JSValueIsBoolean(Ctx_val(ctx), Value_val(v)));
}

CAMLprim value caml_jsc_value_is_number(value ctx, value v) {
    return Val_bool(JSValueIsNumber(Ctx_val(ctx), Value_val(v)));
}

CAMLprim value caml_jsc_value_is_string(value ctx, value v) {
    return Val_bool(JSValueIsString(Ctx_val(ctx), Value_val(v)));
}

CAMLprim value caml_jsc_value_is_object(value ctx, value v) {
    return Val_bool(JSValueIsObject(Ctx_val(ctx), Value_val(v)));
}

CAMLprim value caml_jsc_value_is_array(value ctx, value v) {
    return Val_bool(JSValueIsArray(Ctx_val(ctx), Value_val(v)));
}

CAMLprim value caml_jsc_value_to_boolean(value ctx, value v) {
    return Val_bool(JSValueToBoolean(Ctx_val(ctx), Value_val(v)));
}

CAMLprim value caml_jsc_value_to_number(value ctx, value v) {
    double result = JSValueToNumber(Ctx_val(ctx), Value_val(v), NULL);
    return caml_copy_double(result);
}

CAMLprim value caml_jsc_value_to_string_copy(value ctx, value v) {
    CAMLparam2(ctx, v);
    CAMLlocal3(result, str_val, exn_val);

    JSValueRef exception = NULL;
    JSStringRef str = JSValueToStringCopy(Ctx_val(ctx), Value_val(v), &exception);

    str_val = caml_copy_nativeint((intnat)str);
    exn_val = caml_copy_nativeint((intnat)exception);

    result = caml_alloc_tuple(2);
    Store_field(result, 0, str_val);
    Store_field(result, 1, exn_val);

    CAMLreturn(result);
}

CAMLprim value caml_jsc_value_make_undefined(value ctx) {
    return Val_value(JSValueMakeUndefined(Ctx_val(ctx)));
}

CAMLprim value caml_jsc_value_make_null(value ctx) {
    return Val_value(JSValueMakeNull(Ctx_val(ctx)));
}

CAMLprim value caml_jsc_value_make_boolean(value ctx, value b) {
    return Val_value(JSValueMakeBoolean(Ctx_val(ctx), Bool_val(b)));
}

CAMLprim value caml_jsc_value_make_number(value ctx, value num) {
    return Val_value(JSValueMakeNumber(Ctx_val(ctx), Double_val(num)));
}

CAMLprim value caml_jsc_value_make_string(value ctx, value js_str) {
    return Val_value(JSValueMakeString(Ctx_val(ctx), String_val_jsc(js_str)));
}

CAMLprim value caml_jsc_value_protect(value ctx, value v) {
    JSValueProtect(Ctx_val(ctx), Value_val(v));
    return Val_unit;
}

CAMLprim value caml_jsc_value_unprotect(value ctx, value v) {
    JSValueUnprotect(Ctx_val(ctx), Value_val(v));
    return Val_unit;
}

CAMLprim value caml_jsc_object_make(value ctx) {
    return Val_object(JSObjectMake(Ctx_val(ctx), NULL, NULL));
}

CAMLprim value caml_jsc_object_get_property(value ctx, value obj, value name) {
    CAMLparam3(ctx, obj, name);
    CAMLlocal3(result, val_nativeint, exn_nativeint);

    JSValueRef exception = NULL;
    JSValueRef val = JSObjectGetProperty(Ctx_val(ctx), Object_val(obj),
                                          String_val_jsc(name), &exception);

    val_nativeint = caml_copy_nativeint((intnat)val);
    exn_nativeint = caml_copy_nativeint((intnat)exception);

    result = caml_alloc_tuple(2);
    Store_field(result, 0, val_nativeint);
    Store_field(result, 1, exn_nativeint);

    CAMLreturn(result);
}

CAMLprim value caml_jsc_object_set_property(value ctx, value obj, value name,
                                             value val, value attrs) {
    CAMLparam5(ctx, obj, name, val, attrs);
    CAMLlocal1(result);

    JSValueRef exception = NULL;
    JSObjectSetProperty(Ctx_val(ctx), Object_val(obj), String_val_jsc(name),
                        Value_val(val), Int_val(attrs), &exception);

    CAMLreturn(Val_value(exception));
}

CAMLprim value caml_jsc_object_has_property(value ctx, value obj, value name) {
    return Val_bool(JSObjectHasProperty(Ctx_val(ctx), Object_val(obj),
                                         String_val_jsc(name)));
}

CAMLprim value caml_jsc_object_get_property_at_index(value ctx, value obj, value idx) {
    CAMLparam3(ctx, obj, idx);
    CAMLlocal3(result, val_nativeint, exn_nativeint);

    JSValueRef exception = NULL;
    JSValueRef val = JSObjectGetPropertyAtIndex(Ctx_val(ctx), Object_val(obj),
                                                 Int_val(idx), &exception);

    val_nativeint = caml_copy_nativeint((intnat)val);
    exn_nativeint = caml_copy_nativeint((intnat)exception);

    result = caml_alloc_tuple(2);
    Store_field(result, 0, val_nativeint);
    Store_field(result, 1, exn_nativeint);

    CAMLreturn(result);
}

CAMLprim value caml_jsc_object_set_property_at_index(value ctx, value obj,
                                                      value idx, value val) {
    CAMLparam4(ctx, obj, idx, val);
    CAMLlocal1(result);

    JSValueRef exception = NULL;
    JSObjectSetPropertyAtIndex(Ctx_val(ctx), Object_val(obj), Int_val(idx),
                                Value_val(val), &exception);

    CAMLreturn(Val_value(exception));
}

CAMLprim value caml_jsc_object_is_function(value ctx, value obj) {
    return Val_bool(JSObjectIsFunction(Ctx_val(ctx), Object_val(obj)));
}

CAMLprim value caml_jsc_object_make_array(value ctx, value arr) {
    CAMLparam2(ctx, arr);
    CAMLlocal3(result, arr_nativeint, exn_nativeint);

    size_t len = Wosize_val(arr);
    JSValueRef exception = NULL;
    JSObjectRef array;

    if (len == 0) {
        array = JSObjectMakeArray(Ctx_val(ctx), 0, NULL, &exception);
    } else {
        JSValueRef* values = malloc(len * sizeof(JSValueRef));
        if (!values) caml_raise_out_of_memory();

        for (size_t i = 0; i < len; i++) {
            values[i] = Value_val(Field(arr, i));
        }

        array = JSObjectMakeArray(Ctx_val(ctx), len, values, &exception);
        free(values);
    }

    arr_nativeint = caml_copy_nativeint((intnat)array);
    exn_nativeint = caml_copy_nativeint((intnat)exception);

    result = caml_alloc_tuple(2);
    Store_field(result, 0, arr_nativeint);
    Store_field(result, 1, exn_nativeint);

    CAMLreturn(result);
}

static JSValueRef callback_trampoline(
    JSContextRef ctx,
    JSObjectRef function,
    JSObjectRef thisObject,
    size_t argumentCount,
    const JSValueRef arguments[],
    JSValueRef* exception
) {
    CAMLparam0();
    CAMLlocal4(callback_fn, args_array, result, ctx_val);

    (void)thisObject;
    (void)exception;

    static const value* lookup_callback = NULL;
    if (lookup_callback == NULL) {
        lookup_callback = caml_named_value("jsc_lookup_callback");
    }

    if (lookup_callback == NULL) {
        CAMLreturnT(JSValueRef, JSValueMakeUndefined(ctx));
    }

    callback_fn = caml_callback(*lookup_callback, Val_object(function));

    if (callback_fn == Val_none) {
        CAMLreturnT(JSValueRef, JSValueMakeUndefined(ctx));
    }

    callback_fn = Field(callback_fn, 0);

    args_array = caml_alloc(argumentCount, 0);
    for (size_t i = 0; i < argumentCount; i++) {
        value arg_val = caml_copy_nativeint((intnat)arguments[i]);
        Store_field(args_array, i, arg_val);
    }

    ctx_val = Val_ctx(ctx);
    result = caml_callback2(callback_fn, ctx_val, args_array);

    CAMLreturnT(JSValueRef, Value_val(result));
}

CAMLprim value caml_jsc_object_make_function_with_callback(value ctx, value name) {
    CAMLparam2(ctx, name);

    JSStringRef js_name = NULL;
    if (Is_block(name)) {
        js_name = String_val_jsc(Field(name, 0));
    }

    JSObjectRef fn = JSObjectMakeFunctionWithCallback(Ctx_val(ctx), js_name,
                                                       callback_trampoline);

    CAMLreturn(Val_object(fn));
}

CAMLprim value caml_jsc_object_call_as_function(value ctx, value fn, value this_obj,
                                                 value args) {
    CAMLparam4(ctx, fn, this_obj, args);
    CAMLlocal3(result, ret_nativeint, exn_nativeint);

    size_t len = Wosize_val(args);
    JSValueRef exception = NULL;
    JSValueRef ret;

    JSObjectRef this_ptr = Is_block(this_obj) ? Object_val(Field(this_obj, 0)) : NULL;

    if (len == 0) {
        ret = JSObjectCallAsFunction(Ctx_val(ctx), Object_val(fn), this_ptr,
                                      0, NULL, &exception);
    } else {
        JSValueRef* values = malloc(len * sizeof(JSValueRef));
        if (!values) caml_raise_out_of_memory();

        for (size_t i = 0; i < len; i++) {
            values[i] = Value_val(Field(args, i));
        }

        ret = JSObjectCallAsFunction(Ctx_val(ctx), Object_val(fn), this_ptr,
                                      len, values, &exception);
        free(values);
    }

    ret_nativeint = caml_copy_nativeint((intnat)ret);
    exn_nativeint = caml_copy_nativeint((intnat)exception);

    result = caml_alloc_tuple(2);
    Store_field(result, 0, ret_nativeint);
    Store_field(result, 1, exn_nativeint);

    CAMLreturn(result);
}

CAMLprim value caml_jsc_object_make_deferred_promise(value ctx) {
    CAMLparam1(ctx);
    CAMLlocal5(result, promise_val, resolve_val, reject_val, exn_val);

    JSObjectRef resolve = NULL;
    JSObjectRef reject = NULL;
    JSValueRef exception = NULL;

    JSObjectRef promise = JSObjectMakeDeferredPromise(Ctx_val(ctx), &resolve,
                                                       &reject, &exception);

    promise_val = caml_copy_nativeint((intnat)promise);
    resolve_val = caml_copy_nativeint((intnat)resolve);
    reject_val = caml_copy_nativeint((intnat)reject);
    exn_val = caml_copy_nativeint((intnat)exception);

    result = caml_alloc_tuple(4);
    Store_field(result, 0, promise_val);
    Store_field(result, 1, resolve_val);
    Store_field(result, 2, reject_val);
    Store_field(result, 3, exn_val);

    CAMLreturn(result);
}

/* Convert exception to string immediately in C, before any OCaml allocations */
static char* exception_to_string(JSContextRef ctx, JSValueRef exception) {
    if (exception == NULL) return NULL;

    JSStringRef js_str = JSValueToStringCopy(ctx, exception, NULL);
    if (js_str == NULL) return strdup("Unknown error");

    size_t max_size = JSStringGetMaximumUTF8CStringSize(js_str);
    char* buf = malloc(max_size);
    if (!buf) {
        JSStringRelease(js_str);
        return strdup("Unknown error");
    }

    JSStringGetUTF8CString(js_str, buf, max_size);
    JSStringRelease(js_str);
    return buf;
}

CAMLprim value caml_jsc_evaluate_script(value ctx, value script) {
    CAMLparam2(ctx, script);
    CAMLlocal3(result, ret_val, exn_str_val);

    JSValueRef exception = NULL;
    JSValueRef ret = JSEvaluateScript(Ctx_val(ctx), String_val_jsc(script),
                                       NULL, NULL, 1, &exception);

    char* exn_str = exception_to_string(Ctx_val(ctx), exception);
    ret_val = caml_copy_nativeint((intnat)ret);

    if (exn_str != NULL) {
        exn_str_val = caml_copy_string(exn_str);
        free(exn_str);
    } else {
        exn_str_val = caml_copy_string("");
    }

    result = caml_alloc_tuple(2);
    Store_field(result, 0, ret_val);
    Store_field(result, 1, exn_str_val);

    CAMLreturn(result);
}

CAMLprim value caml_jsc_null_ptr(value unit) {
    (void)unit;
    return caml_copy_nativeint(0);
}

CAMLprim value caml_jsc_is_null_ptr(value ptr) {
    return Val_bool(Nativeint_val(ptr) == 0);
}

/* Optimized variants that skip exception handling */

CAMLprim value caml_jsc_object_get_property_at_index_noexn(value ctx, value obj, value idx) {
    CAMLparam3(ctx, obj, idx);
    JSValueRef val = JSObjectGetPropertyAtIndex(Ctx_val(ctx), Object_val(obj),
                                                 Int_val(idx), NULL);
    CAMLreturn(Val_value(val));
}

CAMLprim value caml_jsc_object_set_property_at_index_noexn(value ctx, value obj,
                                                            value idx, value val) {
    JSObjectSetPropertyAtIndex(Ctx_val(ctx), Object_val(obj), Int_val(idx),
                                Value_val(val), NULL);
    return Val_unit;
}

CAMLprim value caml_jsc_object_make_array_noexn(value ctx, value arr) {
    CAMLparam2(ctx, arr);

    size_t len = Wosize_val(arr);
    JSObjectRef array;

    if (len == 0) {
        array = JSObjectMakeArray(Ctx_val(ctx), 0, NULL, NULL);
    } else {
        JSValueRef* values = malloc(len * sizeof(JSValueRef));
        if (!values) caml_raise_out_of_memory();

        for (size_t i = 0; i < len; i++) {
            values[i] = Value_val(Field(arr, i));
        }

        array = JSObjectMakeArray(Ctx_val(ctx), len, values, NULL);
        free(values);
    }

    CAMLreturn(Val_object(array));
}

CAMLprim value caml_jsc_object_get_property_noexn(value ctx, value obj, value name) {
    CAMLparam3(ctx, obj, name);
    JSValueRef val = JSObjectGetProperty(Ctx_val(ctx), Object_val(obj),
                                          String_val_jsc(name), NULL);
    CAMLreturn(Val_value(val));
}

CAMLprim value caml_jsc_object_set_property_noexn(value ctx, value obj, value name,
                                                   value val, value attrs) {
    JSObjectSetProperty(Ctx_val(ctx), Object_val(obj), String_val_jsc(name),
                        Value_val(val), Int_val(attrs), NULL);
    return Val_unit;
}
