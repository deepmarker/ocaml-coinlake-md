/* Writes Coinlake's market data messages from C: what every message of ours has in common,
   over the codec generated from the schema (coinlake_md_sbe.h). Each message is preceded
   by its length, which does not count itself.

   The caller reserves the bytes: nothing here checks that [out] has room. */

#ifndef COINLAKE_MD_H
#define COINLAKE_MD_H

#include <stddef.h>
#include <stdint.h>
#include "coinlake_md_sbe.h"

#ifdef __cplusplus
extern "C" {
#endif

/* What the producer knows once it has the symbol. */
typedef struct {
    uint16_t publisher_id;
    uint32_t instrument_id;
    int qty_scale; /* a size is scaled by 10^qty_scale */
    int64_t ts_recv; /* nanoseconds since the epoch */
} md_ids;

/* A price is a multiple of 1e-9. */
#define MD_PRICE_SCALE 9

/* An absent price (or any int64), count (or any uint32) and enum: SBE's nulls. */
#define MD_NO_PRICE INT64_MIN
#define MD_NO_COUNT UINT32_MAX
#define MD_NO_ENUM 0xFF

/* A count of 65535 is the null of its type. */
#define MD_MAX_LEVELS 0xFFFE

#define MD_LENGTH_SIZE sizeof(uint32_t)

/* The bytes of a message whose block is [block] long, its length included. */
static inline size_t md_message_size(size_t block) {
    return MD_LENGTH_SIZE + (size_t)coinlake_md_messageHeader_encoded_length() + block;
}

static inline size_t md_trade_size(void) {
    return md_message_size(coinlake_md_trade_sbe_block_length());
}

static inline size_t md_quote_size(void) {
    return md_message_size(coinlake_md_quote_sbe_block_length());
}

static inline size_t md_option_trade_size(void) {
    return md_message_size(coinlake_md_optionTrade_sbe_block_length());
}

static inline size_t md_option_ticker_size(void) {
    return md_message_size(coinlake_md_optionTicker_sbe_block_length());
}

/* A book with no level, and what each level adds. */
static inline size_t md_book_size(void) {
    return md_message_size(coinlake_md_book_sbe_block_length())
           + (size_t)coinlake_md_book_levels_sbe_header_size();
}

static inline size_t md_level_size(void) {
    return (size_t)coinlake_md_book_levels_sbe_block_length();
}

/* The receive time less [ts], in nanoseconds, held to what an int32 can say. */
static inline int32_t md_delta(const md_ids *ids, int64_t ts) {
    int64_t d = ids->ts_recv - ts;
    return (int32_t)(d > INT32_MAX ? INT32_MAX : d < INT32_MIN ? INT32_MIN : d);
}

/* Starts [message] at [out], [size] bytes long with its length. */
#define MD_START(message, codec, out, size)                                              \
    do {                                                                                 \
        struct coinlake_md_messageHeader hd;                                             \
        uint32_t length = SBE_LITTLE_ENDIAN_ENCODE_32((uint32_t)((size)-MD_LENGTH_SIZE)); \
        memcpy((out), &length, sizeof length);                                           \
        coinlake_md_##message##_wrap_and_apply_header(                                   \
            (codec), (char *)(out), MD_LENGTH_SIZE, (size), &hd);                        \
    } while (0)

static inline uint8_t *md_put_trade(uint8_t *out, const md_ids *ids, int64_t ts_evt,
                                    int64_t price, int64_t qty, char side,
                                    int64_t sequence, int32_t ts_in_delta) {
    struct coinlake_md_trade m;
    size_t size = md_trade_size();
    MD_START(trade, &m, out, size);
    coinlake_md_trade_set_tsEvent(&m, ts_evt);
    coinlake_md_trade_set_tsRecv(&m, ids->ts_recv);
    coinlake_md_trade_set_px(&m, price);
    coinlake_md_trade_set_qty(&m, qty);
    coinlake_md_trade_set_sequence(&m, (uint64_t)sequence);
    coinlake_md_trade_set_tsInDelta(&m, ts_in_delta);
    coinlake_md_trade_set_instrumentId(&m, ids->instrument_id);
    coinlake_md_trade_set_publisherId(&m, ids->publisher_id);
    coinlake_md_trade_set_pxExponent(&m, -MD_PRICE_SCALE);
    coinlake_md_trade_set_qtyExponent(&m, (int8_t)-ids->qty_scale);
    coinlake_md_trade_set_side(&m, (enum coinlake_md_side)side);
    return out + size;
}

/* What an option's trade says more than another: the option's mark price and that of what
   it is on (MD_NO_PRICE if absent), the volatility its price implies (MD_NO_COUNT), and
   whether it was a block trade, and the leg of a combo. */
typedef struct {
    int64_t mark_px;
    int64_t index_px;
    uint32_t iv;
    int8_t iv_exponent;
    uint8_t block;
    uint8_t combo;
} md_option_fill;

static inline uint8_t *md_put_option_trade(uint8_t *out, const md_ids *ids, int64_t ts_evt,
                                           int64_t price, int64_t qty, char side,
                                           int64_t sequence, const md_option_fill *o,
                                           int32_t ts_in_delta) {
    struct coinlake_md_optionTrade m;
    struct coinlake_md_tradeFlags flags;
    size_t size = md_option_trade_size();
    MD_START(optionTrade, &m, out, size);
    coinlake_md_optionTrade_set_tsEvent(&m, ts_evt);
    coinlake_md_optionTrade_set_tsRecv(&m, ids->ts_recv);
    coinlake_md_optionTrade_set_px(&m, price);
    coinlake_md_optionTrade_set_qty(&m, qty);
    coinlake_md_optionTrade_set_sequence(&m, (uint64_t)sequence);
    coinlake_md_optionTrade_set_markPx(&m, o->mark_px);
    coinlake_md_optionTrade_set_indexPx(&m, o->index_px);
    coinlake_md_optionTrade_set_tsInDelta(&m, ts_in_delta);
    coinlake_md_optionTrade_set_instrumentId(&m, ids->instrument_id);
    coinlake_md_optionTrade_set_iv(&m, o->iv);
    coinlake_md_optionTrade_set_publisherId(&m, ids->publisher_id);
    coinlake_md_optionTrade_set_pxExponent(&m, -MD_PRICE_SCALE);
    coinlake_md_optionTrade_set_qtyExponent(&m, (int8_t)-ids->qty_scale);
    coinlake_md_optionTrade_set_markExponent(&m, -MD_PRICE_SCALE);
    coinlake_md_optionTrade_set_indexExponent(&m, -MD_PRICE_SCALE);
    coinlake_md_optionTrade_set_ivExponent(&m, o->iv_exponent);
    coinlake_md_optionTrade_set_side(&m, (enum coinlake_md_side)side);
    coinlake_md_optionTrade_flags(&m, &flags);
    coinlake_md_tradeFlags_clear(&flags);
    coinlake_md_tradeFlags_set_block(&flags, o->block != 0);
    coinlake_md_tradeFlags_set_combo(&flags, o->combo != 0);
    return out + size;
}

/* The best level of both sides. */
static inline uint8_t *md_put_quote(uint8_t *out, const md_ids *ids, int64_t ts_evt,
                                    int64_t bid_px, int64_t ask_px, int64_t bid_qty,
                                    int64_t ask_qty, uint32_t bid_count,
                                    uint32_t ask_count, int64_t update_id,
                                    int32_t ts_in_delta) {
    struct coinlake_md_quote m;
    size_t size = md_quote_size();
    MD_START(quote, &m, out, size);
    coinlake_md_quote_set_tsEvent(&m, ts_evt);
    coinlake_md_quote_set_tsRecv(&m, ids->ts_recv);
    coinlake_md_quote_set_bidPx(&m, bid_px);
    coinlake_md_quote_set_bidQty(&m, bid_qty);
    coinlake_md_quote_set_askPx(&m, ask_px);
    coinlake_md_quote_set_askQty(&m, ask_qty);
    coinlake_md_quote_set_updateId(&m, (uint64_t)update_id);
    coinlake_md_quote_set_bidCount(&m, bid_count);
    coinlake_md_quote_set_askCount(&m, ask_count);
    coinlake_md_quote_set_tsInDelta(&m, ts_in_delta);
    coinlake_md_quote_set_instrumentId(&m, ids->instrument_id);
    coinlake_md_quote_set_publisherId(&m, ids->publisher_id);
    coinlake_md_quote_set_pxExponent(&m, -MD_PRICE_SCALE);
    coinlake_md_quote_set_qtyExponent(&m, (int8_t)-ids->qty_scale);
    return out + size;
}

static inline uint8_t *md_put_level(uint8_t *out, char side, int64_t price, int64_t qty) {
    struct coinlake_md_book_levels l;
    l.buffer = (char *)out;
    l.offset = 0;
    coinlake_md_book_levels_set_px(&l, price);
    coinlake_md_book_levels_set_qty(&l, qty);
    coinlake_md_book_levels_set_side(&l, (enum coinlake_md_side)side);
    return out + md_level_size();
}

/* A book is its levels, then what comes ahead of them, once they are counted:
   [out] is where the message starts and [end] where its levels, which started
   at [out + md_book_size()], do. What the connection knows of it (its session,
   coverage, origin and rule) is left absent, for the caller to put. Its length,
   or -1 when it holds more levels than a message can. */
static inline long md_book_finish(uint8_t *out, uint8_t *end, const md_ids *ids,
                                  int64_t ts_evt, int64_t first_id, int64_t last_id,
                                  int32_t ts_in_delta, int snapshot) {
    struct coinlake_md_book m;
    struct coinlake_md_book_levels l;
    struct coinlake_md_bookFlags flags;
    size_t size = (size_t)(end - out);
    size_t levels = (size - md_book_size()) / md_level_size();
    if (levels > MD_MAX_LEVELS) return -1;
    MD_START(book, &m, out, size);
    coinlake_md_book_set_tsEvent(&m, ts_evt);
    coinlake_md_book_set_tsRecv(&m, ids->ts_recv);
    coinlake_md_book_set_sessionId(&m, 0);
    coinlake_md_book_set_firstUpdateId(&m, (uint64_t)first_id);
    coinlake_md_book_set_lastUpdateId(&m, (uint64_t)last_id);
    coinlake_md_book_set_tsInDelta(&m, ts_in_delta);
    coinlake_md_book_set_instrumentId(&m, ids->instrument_id);
    coinlake_md_book_set_coverage(&m, MD_NO_COUNT);
    coinlake_md_book_set_publisherId(&m, ids->publisher_id);
    coinlake_md_book_set_pxExponent(&m, -MD_PRICE_SCALE);
    coinlake_md_book_set_qtyExponent(&m, (int8_t)-ids->qty_scale);
    coinlake_md_book_set_origin(&m, (enum coinlake_md_origin)MD_NO_ENUM);
    coinlake_md_book_set_rule(&m, (enum coinlake_md_rule)MD_NO_ENUM);
    coinlake_md_book_flags(&m, &flags);
    coinlake_md_bookFlags_clear(&flags);
    coinlake_md_bookFlags_set_snapshot(&flags, snapshot != 0);
    coinlake_md_book_levels_set_count(&m, &l, (uint16_t)levels);
    return (long)size;
}

/* What a venue computes of an option. Any price, greek, size or volatility may be
   absent: MD_NO_PRICE, or MD_NO_COUNT for a volatility. */
typedef struct {
    int64_t ts_event;
    int64_t mark_px;
    int64_t forward_px;
    int64_t index_px;
    int64_t open_interest;
    int64_t delta;
    int64_t gamma;
    int64_t vega;
    int64_t theta;
    int64_t rho;
    int64_t bid_px;
    int64_t ask_px;
    int64_t volume;
    uint32_t mark_iv;
    uint32_t bid_iv;
    uint32_t ask_iv;
    int8_t greeks_exponent;
    int8_t iv_exponent;
} md_option;

static inline uint8_t *md_put_option_ticker(uint8_t *out, const md_ids *ids,
                                            const md_option *o, int32_t ts_in_delta) {
    struct coinlake_md_optionTicker m;
    size_t size = md_option_ticker_size();
    MD_START(optionTicker, &m, out, size);
    coinlake_md_optionTicker_set_tsEvent(&m, o->ts_event);
    coinlake_md_optionTicker_set_tsRecv(&m, ids->ts_recv);
    coinlake_md_optionTicker_set_markPx(&m, o->mark_px);
    coinlake_md_optionTicker_set_forwardPx(&m, o->forward_px);
    coinlake_md_optionTicker_set_indexPx(&m, o->index_px);
    coinlake_md_optionTicker_set_openInterest(&m, o->open_interest);
    coinlake_md_optionTicker_set_delta(&m, o->delta);
    coinlake_md_optionTicker_set_gamma(&m, o->gamma);
    coinlake_md_optionTicker_set_vega(&m, o->vega);
    coinlake_md_optionTicker_set_theta(&m, o->theta);
    coinlake_md_optionTicker_set_rho(&m, o->rho);
    coinlake_md_optionTicker_set_tsInDelta(&m, ts_in_delta);
    coinlake_md_optionTicker_set_instrumentId(&m, ids->instrument_id);
    coinlake_md_optionTicker_set_markIv(&m, o->mark_iv);
    coinlake_md_optionTicker_set_bidIv(&m, o->bid_iv);
    coinlake_md_optionTicker_set_askIv(&m, o->ask_iv);
    coinlake_md_optionTicker_set_publisherId(&m, ids->publisher_id);
    coinlake_md_optionTicker_set_markExponent(&m, -MD_PRICE_SCALE);
    coinlake_md_optionTicker_set_forwardExponent(&m, -MD_PRICE_SCALE);
    coinlake_md_optionTicker_set_indexExponent(&m, -MD_PRICE_SCALE);
    coinlake_md_optionTicker_set_qtyExponent(&m, (int8_t)-ids->qty_scale);
    coinlake_md_optionTicker_set_greeksExponent(&m, o->greeks_exponent);
    coinlake_md_optionTicker_set_ivExponent(&m, o->iv_exponent);
    coinlake_md_optionTicker_set_bidPx(&m, o->bid_px);
    coinlake_md_optionTicker_set_askPx(&m, o->ask_px);
    coinlake_md_optionTicker_set_volume(&m, o->volume);
    return out + size;
}

#ifdef __cplusplus
}
#endif

#endif
