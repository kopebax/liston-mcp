#include "liston_ts.h"
#include <stdbool.h>
#include <stdlib.h>
#include <time.h>
#include <tree_sitter/api.h>

/* A pathological file must not be able to block indexing forever. */
#define PARSE_BUDGET_SECONDS 10

typedef struct {
  const char *text;
  uint32_t length;
} Source;

static const char *read_source(void *payload, uint32_t offset, TSPoint point, uint32_t *read) {
  (void)point;
  const Source *source = payload;
  if (offset >= source->length) {
    *read = 0;
    return "";
  }
  *read = source->length - offset;
  return source->text + offset;
}

static bool out_of_time(TSParseState *state) {
  return time(NULL) > *(const time_t *)state->payload;
}

int liston_parse(const TSLanguage *language, const char *text, uint32_t length,
                 ListonNode **nodes, uint32_t *count) {
  *nodes = NULL;
  *count = 0;
  TSParser *parser = ts_parser_new();
  if (!parser) return 3;
  if (!ts_parser_set_language(parser, language)) {
    ts_parser_delete(parser);
    return 1;
  }
  Source source = {text, length};
  time_t deadline = time(NULL) + PARSE_BUDGET_SECONDS;
  TSInput input = {&source, read_source, TSInputEncodingUTF8, NULL};
  TSParseOptions options = {&deadline, out_of_time};
  TSTree *tree = ts_parser_parse_with_options(parser, NULL, input, options);
  ts_parser_delete(parser);
  if (!tree) return 2;

  TSNode root = ts_tree_root_node(tree);
  uint32_t total = ts_node_descendant_count(root);
  ListonNode *out = malloc(sizeof(ListonNode) * (size_t)(total ? total : 1));
  if (!out) {
    ts_tree_delete(tree);
    return 3;
  }

  /* An explicit cursor walk keeps deeply nested input off the C stack. */
  TSTreeCursor cursor = ts_tree_cursor_new(root);
  uint32_t used = 0;
  bool running = true;
  while (running && used < total) {
    TSNode node = ts_tree_cursor_current_node(&cursor);
    out[used++] = (ListonNode){
        ts_node_start_byte(node), ts_node_end_byte(node),
        ts_node_start_point(node).row, ts_node_end_point(node).row,
        ts_node_descendant_count(node) - 1,
        ts_node_symbol(node), ts_tree_cursor_current_field_id(&cursor),
        ts_node_is_named(node)};
    if (ts_tree_cursor_goto_first_child(&cursor)) continue;
    while (!ts_tree_cursor_goto_next_sibling(&cursor)) {
      if (!ts_tree_cursor_goto_parent(&cursor)) {
        running = false;
        break;
      }
    }
  }
  ts_tree_cursor_delete(&cursor);
  ts_tree_delete(tree);
  *nodes = out;
  *count = used;
  return 0;
}

void liston_free(ListonNode *nodes) { free(nodes); }

const char *liston_symbol_name(const TSLanguage *language, uint16_t symbol) {
  const char *name = ts_language_symbol_name(language, symbol);
  return name ? name : "ERROR";
}
uint32_t liston_symbol_count(const TSLanguage *language) { return ts_language_symbol_count(language); }
const char *liston_field_name(const TSLanguage *language, uint16_t field) {
  const char *name = ts_language_field_name_for_id(language, field);
  return name ? name : "";
}
uint32_t liston_field_count(const TSLanguage *language) { return ts_language_field_count(language); }
