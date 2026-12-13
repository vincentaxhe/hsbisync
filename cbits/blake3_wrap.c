/* 给 Haskell FFI 的最小包装：分配/更新/收尾/释放。
 * blake3_hasher 的结构体布局对 Haskell 不透明，所以分配放在 C 侧。 */
#include "blake3.h"
#include <stdlib.h>
#include <stdint.h>

void *hss_blake3_new(void) {
    blake3_hasher *h = (blake3_hasher *)malloc(sizeof(blake3_hasher));
    if (h) blake3_hasher_init(h);
    return h;
}

void hss_blake3_update(void *p, const void *data, size_t len) {
    blake3_hasher_update((blake3_hasher *)p, data, len);
}

void hss_blake3_finalize(void *p, uint8_t *out, size_t len) {
    blake3_hasher_finalize((blake3_hasher *)p, out, len);
}

void hss_blake3_free(void *p) {
    free(p);
}
