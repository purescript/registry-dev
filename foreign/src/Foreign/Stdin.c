#include "iris.h"
#include <stdio.h>
#include <stdlib.h>

iris_string *Registry_Foreign_Stdin__readText(void) {
  char *text = NULL;
  size_t capacity = 0;
  ssize_t length = getdelim(&text, &capacity, '\0', stdin);
  if (!feof(stdin) || ferror(stdin)) {
    free(text);
    iris_fail("Expected a UTF-8 text stream without NUL bytes");
  }
  iris_string *result = length < 0 ? iris_string_new(0) : iris_string_from_utf8(text, length);
  free(text);
  return result;
}
