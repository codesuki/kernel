#include "user.h"

#include <stdio.h>

int status_code;

#define assert_eq_int(actual, expected)                                 \
  do {                                                                  \
    int _exp = (expected);                                              \
    int _act = (actual);                                                \
    if (_exp != _act) {                                                 \
      status_code = 1;                                                          \
      fprintf(stderr, "FAIL at %s:%d: expected %d, got %d\n", __FILE__, \
	      __LINE__, _exp, _act);                                    \
    }                                                                   \
  } while (0)

void test_strlen() {
  assert_eq_int(my_strlen("test"), 4);
  assert_eq_int(my_strlen("te\0st"), 2);
}

void test_strcmp() {

}

void test_strchr() {

}

void test_strstr() {}


int main() {
  test_strlen();
  return status_code;
}
