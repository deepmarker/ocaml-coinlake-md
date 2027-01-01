/* Each writer of coinlake_md.h, given its values as an array of int64. */
#include <caml/bigarray.h>
#include <caml/mlvalues.h>
#include <coinlake_md.h>

static uint32_t u32(int64_t v) { return (uint32_t)v; }

value md_c_write(value kind, value values, value buf) {
    const int64_t *v = Caml_ba_data_val(values);
    uint8_t *out = Caml_ba_data_val(buf);
    md_ids ids = {(uint16_t)v[0], u32(v[1]), (int)v[2], v[3]};
    int32_t delta = md_delta(&ids, v[4]);
    v += 5;
    switch (Int_val(kind)) {
    case 0:
        return Val_long(md_put_trade(out, &ids, v[0], v[1], v[2], (char)v[3], v[4], delta) - out);
    case 1:
        return Val_long(md_put_quote(out, &ids, v[0], v[1], v[2], v[3], v[4], u32(v[5]),
                                     u32(v[6]), v[7], delta) - out);
    case 2: {
        uint8_t *p = out + md_book_size();
        for (int64_t i = 0; i < v[4]; i++) p = md_put_level(p, i % 2 ? 'A' : 'B', v[5], i);
        return Val_long(md_book_finish(out, p, &ids, v[0], v[1], v[2], delta, (int)v[3]));
    }
    case 3: {
        md_option_fill o = {v[5], v[6], u32(v[7]), (int8_t)v[8], (uint8_t)v[9], (uint8_t)v[10]};
        return Val_long(md_put_option_trade(out, &ids, v[0], v[1], v[2], (char)v[3], v[4], &o,
                                            delta) - out);
    }
    default: {
        md_option o = {v[0], v[1], v[2], v[3], v[4], v[5], v[6], v[7], v[8], v[9], v[10],
                       v[11], v[12], u32(v[13]), u32(v[14]), u32(v[15]), (int8_t)v[16],
                       (int8_t)v[17]};
        return Val_long(md_put_option_ticker(out, &ids, &o, delta) - out);
    }
    }
}
