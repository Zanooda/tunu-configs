#include "vesc_c_if.h"

HEADER

// STM32F405 sector 11 only. Report a run of whole erased pages, or one data page.
static lbm_value inventory(lbm_value *args, lbm_uint argn) {
    if (argn != 1 || !VESC_IF->lbm_is_number(args[0])) {
        return VESC_IF->lbm_enc_sym_eerror;
    }
    unsigned page = VESC_IF->lbm_dec_as_u32(args[0]);
    if (page >= 512) {
        return VESC_IF->lbm_enc_sym_eerror;
    }

    const volatile uint8_t *sector = (const volatile uint8_t *)0x080e0000;
    unsigned start = page * 256;
    unsigned pos = start;
    while (pos < 131072 && sector[pos] == 255) {
        ++pos;
    }

    // Magic, page index and skip count (both big-endian), then optional data.
    uint8_t reply[264] = {'B', 'L', '1', '1', page >> 8, page, 0, 0};
    unsigned skip = (pos - start) / 256;
    reply[6] = skip >> 8;
    reply[7] = skip;
    if (!skip) {
        for (unsigned i = 0; i < 256; ++i) {
            reply[8 + i] = sector[start + i];
        }
    }
    VESC_IF->send_app_data(reply, skip ? 8 : sizeof(reply));
    return VESC_IF->lbm_enc_sym_true;
}

INIT_FUN(lib_info *info) {
    INIT_START
    (void)info;
    return VESC_IF->lbm_add_extension("ext-bl-inventory", inventory);
}
