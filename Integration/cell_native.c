/* Initialize the Lean module behind the fixture's statically linked entry. */
#include <lean/lean.h>
#include <pthread.h>

extern lean_obj_res initialize_linen_Integration_CellNativeWorker(uint8_t builtin);
#ifndef CELL_DISPATCH
#define CELL_DISPATCH linen_cell_fixture_increment_dispatch
#endif
extern lean_obj_res CELL_DISPATCH(lean_obj_arg request);

static pthread_once_t init_once = PTHREAD_ONCE_INIT;
static int initialized;

static void init_cell(void) {
    lean_object *result = initialize_linen_Integration_CellNativeWorker(0);
    initialized = lean_io_result_is_ok(result);
    lean_dec(result);
}

LEAN_EXPORT lean_obj_res linen_cell_fixture_increment(lean_obj_arg request) {
    if (pthread_once(&init_once, init_cell) != 0 || !initialized) {
        lean_dec(request);
        return lean_io_result_mk_error(
            lean_mk_io_user_error(lean_mk_string("could not initialize the linked Cell")));
    }
    return CELL_DISPATCH(request);
}
