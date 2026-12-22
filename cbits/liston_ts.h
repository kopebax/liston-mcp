#ifndef LISTON_TS_H
#define LISTON_TS_H
#include <stdint.h>

typedef struct TSLanguage TSLanguage;

/* One syntax node. Nodes are emitted in pre-order; `descendants` is the size
 * of the subtree below the node, so the tree can be rebuilt without pointers. */
typedef struct {
  uint32_t start_byte, end_byte;
  uint32_t start_row, end_row;
  uint32_t descendants;
  uint16_t symbol;
  uint16_t field; /* 0 when the node has no field name in its parent */
  uint32_t named;
} ListonNode;

/* Parse `source`. Returns 0 on success; the caller frees *nodes with
 * liston_free. Fails with 1 (incompatible grammar), 2 (parse failure or
 * timeout) or 3 (out of memory). */
int liston_parse(const TSLanguage *language, const char *source, uint32_t length,
                 ListonNode **nodes, uint32_t *count);
void liston_free(ListonNode *nodes);

const char *liston_symbol_name(const TSLanguage *language, uint16_t symbol);
uint32_t liston_symbol_count(const TSLanguage *language);
const char *liston_field_name(const TSLanguage *language, uint16_t field);
uint32_t liston_field_count(const TSLanguage *language);
#endif
