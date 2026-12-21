#include <lean/lean.h>
#include <emscripten.h>
#include <string.h>
#include <stdlib.h>
extern void lean_initialize_runtime_module(void);
extern lean_object* initialize_Obj3_Web(uint8_t builtin, lean_object*);
extern lean_object* obj3_init(lean_object*, lean_object*);
extern lean_object* obj3_add_file(lean_object*, lean_object*, lean_object*);
extern lean_object* obj3_set_source(lean_object*, lean_object*, lean_object*);
extern lean_object* obj3_step(lean_object*);
static char* last = 0;
static void keep(const char* s){ free(last); last = strdup(s); }
static int ok(lean_object* r){
  if (lean_io_result_is_ok(r)) return 1;
  keep("the engine reported an internal error"); lean_io_result_show_error(r); return 0;
}
EMSCRIPTEN_KEEPALIVE int w_start(void){
  lean_initialize_runtime_module();
  lean_object* r = initialize_Obj3_Web(1, lean_io_mk_world());
  lean_io_mark_end_initialization();
  int k = ok(r); lean_dec_ref(r); return k;
}
EMSCRIPTEN_KEEPALIVE int w_init(const char* p){ lean_object* r=obj3_init(lean_mk_string(p), lean_io_mk_world()); int k=ok(r); lean_dec_ref(r); return k; }
EMSCRIPTEN_KEEPALIVE int w_add(const char* n,const char* c){ lean_object* r=obj3_add_file(lean_mk_string(n),lean_mk_string(c),lean_io_mk_world()); int k=ok(r); lean_dec_ref(r); return k; }
EMSCRIPTEN_KEEPALIVE int w_source(const char* n,const char* c){ lean_object* r=obj3_set_source(lean_mk_string(n),lean_mk_string(c),lean_io_mk_world()); int k=ok(r)?(int)lean_unbox_uint32(lean_io_result_get_value(r)):-1; lean_dec_ref(r); return k; }
EMSCRIPTEN_KEEPALIVE const char* w_step(void){ lean_object* r=obj3_step(lean_io_mk_world()); if(ok(r)) keep(lean_string_cstr(lean_io_result_get_value(r))); lean_dec_ref(r); return last; }
