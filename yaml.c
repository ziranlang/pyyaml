/* Data-only YAML reader. No object constructors, directives or tag resolution.
   Block indentation is tracked separately from inline flow collection nesting. */
#include "../python/py_common.h"
#include <ctype.h>
#include <zx.h>

typedef struct {
  char *line;
  int indent;
} Line;

typedef struct {
  Line *lines;
  size_t count, current;
} Document;

static char *skip(char *s) {
  while (isblank(*s)) {
    s++;
  }
  return s;
}

static void trim(char *s) {
  size_t n = strlen(s);
  while (n && isspace(s[n - 1])) {
    s[--n] = 0;
  }
}

/* Delimiters inside balanced flow collections and quotes belong to the child. */
static char *delimiter(char *s, char separator, int flow) {
  int level = 0, quote = 0;
  for (char *p = s; *p; p++) {
    if (quote) {
      if (*p == '\\' && quote == '"' && p[1]) {
        p++;
      } else if (*p == quote) {
        quote = 0;
      }
    } else if ((*p == '\'' || *p == '"') &&
               (p == s || isspace(p[-1]) || strchr("[{,: ", p[-1]))) {
      quote = *p;
    } else if (*p == '[' || *p == '{') {
      level++;
    } else if (*p == ']' || *p == '}') {
      level--;
    } else if (!level && *p == separator &&
               (separator != '#' || p == s || isspace(p[-1])) &&
               (separator != ':' || flow || !p[1] || isspace(p[1]))) {
      return p;
    }
  }
  if (quote || level) {
    py_throw("ValueError", "unbalanced YAML scalar or collection");
  }
  return NULL;
}

static Value scalar(char *s) {
  size_t n = strlen(s);
  if (*s == '"') {
    Value parsed = zxv_json_parse_safe(py_str_n(s, n));
    if (!zx_truth(zx_get(parsed, "ok"))) {
      py_throw("ValueError", "invalid double-quoted YAML string");
    }
    return zx_get(parsed, "value");
  }
  if (*s == '\'') {
    if (n < 2 || s[n - 1] != '\'') {
      py_throw("ValueError", "invalid quoted YAML string");
    }
    size_t k = 0;
    for (size_t i = 1; i < n - 1; i++) {
      if (s[i] == '\'' && (++i >= n - 1 || s[i] != '\'')) {
        py_throw("ValueError", "invalid YAML quote");
      }
      s[k++] = s[i];
    }
    return py_str_n(s, k);
  }
  if (!n || !strcmp(s, "~") || !strcmp(s, "null") || !strcmp(s, "Null") ||
      !strcmp(s, "NULL")) {
    return zx_null();
  }
  if (strchr("!&*|>%@`", *s)) {
    py_throw("ValueError", "unsupported YAML tag, alias or scalar");
  }
  if (!strcmp(s, "true") || !strcmp(s, "True") || !strcmp(s, "TRUE") ||
      !strcmp(s, "yes") || !strcmp(s, "Yes") || !strcmp(s, "YES") || !strcmp(s, "on") ||
      !strcmp(s, "On") || !strcmp(s, "ON")) {
    return zx_bool(1);
  }
  if (!strcmp(s, "false") || !strcmp(s, "False") || !strcmp(s, "FALSE") ||
      !strcmp(s, "no") || !strcmp(s, "No") || !strcmp(s, "NO") || !strcmp(s, "off") ||
      !strcmp(s, "Off") || !strcmp(s, "OFF")) {
    return zx_bool(0);
  }
  if (isdigit(*s) || *s == '-' || *s == '+' || *s == '.') {
    char *end = NULL;
    double number = strtod(s, &end);
    if (end != s && !*end) {
      return zx(number);
    }
  }
  return py_str_n(s, n);
}

static Value key_name(char *s) {
  s = skip(s);
  trim(s);
  if (!*s) {
    py_throw("ValueError", "empty YAML key");
  }
  if (*s == '\'' || *s == '"') {
    return scalar(s);
  }
  return py_str_n(s, strlen(s));
}

static Value inline_value(char *s, int depth) {
  if (depth > 100) {
    py_throw("ValueError", "YAML nesting too deep");
  }
  s = skip(s);
  trim(s);
  if (*s != '[' && *s != '{') {
    return scalar(s);
  }
  int list = *s == '[';
  size_t n = strlen(s);
  if (s[n - 1] != (list ? ']' : '}')) {
    py_throw("ValueError", "invalid YAML collection");
  }
  s[n - 1] = 0;
  Value result = list ? zx_array() : zx_object();
  s = skip(s + 1);
  while (*s) {
    char *comma = delimiter(s, ',', 1);
    if (comma) {
      *comma = 0;
    }
    Value key;
    if (list) {
      if (!*s) {
        py_throw("ValueError", "empty YAML sequence entry");
      }
      key = zxv_number(zx_length(result));
    } else {
      char *colon = delimiter(s, ':', 1);
      if (!colon) {
        py_throw("ValueError", "missing YAML mapping separator");
      }
      *colon = 0;
      key = key_name(s);
      s = colon + 1;
    }
    zxv_set(result, key, inline_value(s, depth + 1));
    if (!comma) {
      break;
    }
    s = skip(comma + 1);
  }
  return result;
}

static int sequence(char *s) {
  return *s == '-' && (!s[1] || isspace(s[1]));
}

static Value block(Document *doc, int depth, int indentless) {
  if (depth > 100) {
    py_throw("ValueError", "YAML nesting too deep");
  }
  Line *first = &doc->lines[doc->current];
  int indent = first->indent, list = sequence(first->line);
  Value result = list ? zx_array() : zx_object();
  while (doc->current < doc->count) {
    Line *line = &doc->lines[doc->current];
    /* An indentless sequence ends at the next sibling mapping key. */
    if (line->indent < indent ||
        (indentless && line->indent == indent && !sequence(line->line))) {
      break;
    }
    if (line->indent != indent || sequence(line->line) != list) {
      py_throw("ValueError", "invalid YAML indentation");
    }
    char *s = line->line;
    Value key;
    if (list) {
      key = zxv_number(zx_length(result));
      s = skip(s + 1);
      if (sequence(s) || delimiter(s, ':', 0)) {
        line->indent += (int)(s - line->line);
        line->line = s;
        zxv_set(result, key, block(doc, depth + 1, 0));
        continue;
      }
    } else {
      char *colon = delimiter(s, ':', 0);
      if (!colon) {
        if (line != first) {
          py_throw("ValueError", "missing YAML mapping separator");
        }
        doc->current++;
        return inline_value(s, depth + 1);
      }
      *colon = 0;
      key = key_name(s);
      s = skip(colon + 1);
    }
    doc->current++;
    if (!*s && doc->current < doc->count) {
      Line *next = &doc->lines[doc->current];
      int aligned = !list && next->indent == indent && sequence(next->line);
      if (next->indent > indent || aligned) {
        zxv_set(result, key, block(doc, depth + 1, aligned));
        continue;
      }
    }
    zxv_set(result, key, inline_value(s, depth + 1));
  }
  return result;
}

static Value safe_load(Value context, Value args) {
  (void)context;
  Value kw;
  size_t argc = py_split_args(args, &kw), len;
  Value stream = py_require_arg(args, argc, 0, kw, "stream");
  if (!zxv_is_string(stream)) {
    py_throw("TypeError", "expected a YAML string");
  }
  char *text = py_cstr(stream, &len);
  size_t capacity = 1;
  for (size_t i = 0; i < len; i++) {
    if (!text[i]) {
      py_throw("ValueError", "NUL in YAML input");
    }
    if (text[i] == '\n') {
      capacity++;
    }
  }
  Document doc = {0};
  doc.lines = calloc(capacity, sizeof(Line));
  if (!doc.lines) {
    py_throw("MemoryError", "YAML input too large");
  }
  int started = 0, ended = 0;
  for (char *line = text; line;) {
    char *next = strchr(line, '\n');
    if (next) {
      *next++ = 0;
    }
    char *s = line;
    while (*s == ' ') {
      s++;
    }
    if (*s == '\t') {
      py_throw("ValueError", "tab in YAML indentation");
    }
    char *comment = delimiter(s, '#', 0);
    if (comment) {
      *comment = 0;
    }
    trim(s);
    if (*s) {
      if (ended) {
        py_throw("ValueError", "expected a single YAML document");
      }
      if (!strcmp(s, "---")) {
        if (started) {
          py_throw("ValueError", "expected a single YAML document");
        }
      } else if (!strcmp(s, "...")) {
        ended = 1;
      } else {
        doc.lines[doc.count].line = s;
        doc.lines[doc.count++].indent = (int)(s - line);
      }
      started = 1;
    }
    line = next;
  }
  Value result = doc.count ? block(&doc, 0, 0) : zx_null();
  free(doc.lines);
  free(text);
  if (doc.current != doc.count) {
    py_throw("ValueError", "unexpected YAML content");
  }
  return result;
}

static void zx_module_init(void) {
  zxv_export("safe_load", zxv_bind(safe_load, zx_undefined()));
}
