/* An authenticated Cell uses the compiler's String -> IO String ABI.
   Retain loaded images: Lean initializers can register persistent code. */
#include <lean/lean.h>
#include <stdint.h>

#ifndef _WIN32
#include <dlfcn.h>
#endif

static lean_obj_res cell_load_error(const char *message) {
    return lean_io_result_mk_error(lean_mk_io_user_error(lean_mk_string(message)));
}

LEAN_EXPORT lean_obj_res linen_cell_open_shared(b_lean_obj_arg path) {
#ifdef _WIN32
    (void)path;
    return cell_load_error("Cell shared libraries are supported on Linux and macOS");
#else
    int flags = RTLD_NOW | RTLD_LOCAL;
#ifdef RTLD_FIRST
    flags |= RTLD_FIRST;
#endif
    void *library = dlopen(lean_string_cstr(path), flags);
    if (!library) {
        const char *message = dlerror();
        return cell_load_error(message ? message : "could not open Cell shared library");
    }
    return lean_io_result_mk_ok(lean_box_usize((uintptr_t)library));
#endif
}

LEAN_EXPORT lean_obj_res linen_cell_lookup_shared(size_t address, b_lean_obj_arg symbol) {
#ifdef _WIN32
    (void)address;
    (void)symbol;
    return cell_load_error("Cell shared libraries are supported on Linux and macOS");
#else
    dlerror();
    void *entry = dlsym((void *)(uintptr_t)address, lean_string_cstr(symbol));
    const char *message = dlerror();
    if (message || !entry)
        return cell_load_error(message ? message : "Cell entry point not found");
    return lean_io_result_mk_ok(lean_box_usize((uintptr_t)entry));
#endif
}

LEAN_EXPORT lean_obj_res linen_cell_call_shared(size_t address, lean_obj_arg request) {
    lean_obj_res (*entry)(lean_obj_arg) = (lean_obj_res (*)(lean_obj_arg))(uintptr_t)address;
    return entry(request);
}
