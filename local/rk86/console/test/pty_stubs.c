#define _GNU_SOURCE
#define _XOPEN_SOURCE 600
#include <fcntl.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

/* A pseudo-terminal's master side and the name of its slave. */
CAMLprim value rk86_pty_open(value unit) {
  CAMLparam1(unit);
  CAMLlocal1(result);
  char name[128];
  int fd = posix_openpt(O_RDWR | O_NOCTTY | O_CLOEXEC);
  if (fd < 0) caml_failwith("posix_openpt");
  if (grantpt(fd) < 0 || unlockpt(fd) < 0 || ptsname_r(fd, name, sizeof name) != 0) {
    close(fd);
    caml_failwith("pty");
  }
  result = caml_alloc_tuple(2);
  Store_field(result, 0, Val_int(fd));
  Store_field(result, 1, caml_copy_string(name));
  CAMLreturn(result);
}
