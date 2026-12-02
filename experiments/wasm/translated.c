/* Adapter for the experiment's three-offset kernels and tests/driver.c. */
#include "kernel.h"
#include "wasm-rt-impl.h"
#include "wasm-rt-exceptions.h"
#include <stdlib.h>
#include <string.h>

#if WABT_BIG_ENDIAN
#error "This byte-image test host requires little-endian wasm2c memory layout"
#endif

static int invoke(w2c_kernel *instance, size_t size, const size_t *args) {
    switch (wasm_rt_impl_try()) {
    case WASM_RT_TRAP_NONE:
        w2c_kernel_run(instance, (u32)size, (u32)args[0], (u32)args[1], (u32)args[2]);
        return 1;
    case WASM_RT_TRAP_UNREACHABLE:
        return 0;
    default:
        abort(); /* An unexpected physical trap is a test failure. */
    }
}

int lc_run(unsigned char *image, size_t size, const size_t *args, size_t count) {
    if (count != 3 || size > 65536) abort();
    for (size_t i = 0; i < count; ++i) {
        if (args[i] > UINT32_MAX) abort();
    }
    wasm_rt_init();
    w2c_kernel instance;
    wasm2c_kernel_instantiate(&instance);
    wasm_rt_memory_t *page = w2c_kernel_memory(&instance);
    if (page->size != 65536) abort();
    memset(page->data, 0xa5, page->size);
    memcpy(page->data, image, size);
    int ok = invoke(&instance, size, args);
    memcpy(image, page->data, size);
    for (size_t i = size; i < page->size; ++i) {
        if (page->data[i] != 0xa5) abort();
    }
    wasm2c_kernel_free(&instance);
    wasm_rt_free();
    return ok;
}
