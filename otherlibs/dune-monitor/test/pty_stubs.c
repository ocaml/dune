#if defined(__linux__)
#define _XOPEN_SOURCE 600
#define _DEFAULT_SOURCE
#endif

#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/unixsupport.h>

#if !defined(_WIN32)

#include <errno.h>
#include <fcntl.h>
#include <stdlib.h>
#include <sys/ioctl.h>
#include <termios.h>
#include <unistd.h>

CAMLprim value dune_monitor_openpty(value v_rows, value v_cols) {
  CAMLparam2(v_rows, v_cols);
  CAMLlocal1(res);

  int master = posix_openpt(O_RDWR | O_NOCTTY);
  if (master < 0) {
    uerror("posix_openpt", Nothing);
  }
  if (grantpt(master) < 0) {
    int err = errno;
    close(master);
    unix_error(err, "grantpt", Nothing);
  }
  if (unlockpt(master) < 0) {
    int err = errno;
    close(master);
    unix_error(err, "unlockpt", Nothing);
  }
  const char *slave_name = ptsname(master);
  if (slave_name == NULL) {
    int err = errno;
    close(master);
    unix_error(err, "ptsname", Nothing);
  }
  int slave = open(slave_name, O_RDWR | O_NOCTTY);
  if (slave < 0) {
    int err = errno;
    close(master);
    unix_error(err, "open", Nothing);
  }
  struct winsize ws;
  ws.ws_row = (unsigned short)Int_val(v_rows);
  ws.ws_col = (unsigned short)Int_val(v_cols);
  ws.ws_xpixel = 0;
  ws.ws_ypixel = 0;
  if (ioctl(slave, TIOCSWINSZ, &ws) < 0) {
    int err = errno;
    close(slave);
    close(master);
    unix_error(err, "ioctl(TIOCSWINSZ)", Nothing);
  }

  res = caml_alloc_tuple(2);
  Store_field(res, 0, Val_int(master));
  Store_field(res, 1, Val_int(slave));
  CAMLreturn(res);
}

CAMLprim value dune_monitor_set_winsize(value v_fd, value v_rows,
                                        value v_cols) {
  CAMLparam3(v_fd, v_rows, v_cols);
  struct winsize ws = {.ws_row = (unsigned short)Int_val(v_rows),
                       .ws_col = (unsigned short)Int_val(v_cols)};
  if (ioctl(Int_val(v_fd), TIOCSWINSZ, &ws) < 0) {
    uerror("ioctl(TIOCSWINSZ)", Nothing);
  }
  CAMLreturn(Val_unit);
}

CAMLprim value dune_monitor_set_ctty(value v_fd) {
  CAMLparam1(v_fd);
  if (ioctl(Int_val(v_fd), TIOCSCTTY, 0) < 0) {
    uerror("ioctl(TIOCSCTTY)", Nothing);
  }
  CAMLreturn(Val_unit);
}

#else

CAMLprim value dune_monitor_openpty(value v_rows, value v_cols) {
  (void)v_rows;
  (void)v_cols;
  unix_error(ENOSYS, "openpty", Nothing);
}

CAMLprim value dune_monitor_set_winsize(value v_fd, value v_rows,
                                        value v_cols) {
  (void)v_fd;
  (void)v_rows;
  (void)v_cols;
  unix_error(ENOSYS, "set_winsize", Nothing);
}

CAMLprim value dune_monitor_set_ctty(value v_fd) {
  (void)v_fd;
  unix_error(ENOSYS, "set_ctty", Nothing);
}

#endif
