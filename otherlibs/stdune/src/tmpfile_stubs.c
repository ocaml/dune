#if defined(__linux__)
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#endif

#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#if defined(__linux__)
#include <caml/threads.h>
#include <caml/unixsupport.h>
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <unistd.h>
#endif

CAMLprim value stdune_has_o_tmpfile(value v_unit) {
  (void)v_unit;
#if defined(__linux__) && defined(O_TMPFILE)
  return Val_true;
#else
  return Val_false;
#endif
}

#if defined(__linux__) && defined(O_TMPFILE)

CAMLprim value stdune_open_tmpfile(value v_dir, value v_perm) {
  CAMLparam2(v_dir, v_perm);
  caml_unix_check_path(v_dir, "open");
  char *dir = caml_stat_strdup(String_val(v_dir));
  int perm = Int_val(v_perm);
  int fd;
  caml_release_runtime_system();
  do {
    fd = open(dir, O_WRONLY | O_TMPFILE | O_CLOEXEC, perm);
  } while (fd < 0 && errno == EINTR);
  int saved_errno = errno;
  caml_acquire_runtime_system();
  caml_stat_free(dir);
  if (fd < 0) {
    errno = saved_errno;
    uerror("open", v_dir);
  }
  CAMLreturn(Val_int(fd));
}

CAMLprim value stdune_link_fd(value v_fd, value v_dst) {
  CAMLparam2(v_fd, v_dst);
  caml_unix_check_path(v_dst, "linkat");
  char *dst = caml_stat_strdup(String_val(v_dst));
  int fd = Int_val(v_fd);
  char proc_fd[64];
  snprintf(proc_fd, sizeof(proc_fd), "/proc/self/fd/%d", fd);
  int rc;
  caml_release_runtime_system();
  rc = linkat(AT_FDCWD, proc_fd, AT_FDCWD, dst, AT_SYMLINK_FOLLOW);
  int saved_errno = errno;
  caml_acquire_runtime_system();
  caml_stat_free(dst);
  if (rc < 0) {
    errno = saved_errno;
    uerror("linkat", v_dst);
  }
  CAMLreturn(Val_unit);
}

#else

CAMLprim value stdune_open_tmpfile(value v_dir, value v_perm) {
  (void)v_dir;
  (void)v_perm;
  caml_failwith("open_tmpfile: only on linux");
}

CAMLprim value stdune_link_fd(value v_fd, value v_dst) {
  (void)v_fd;
  (void)v_dst;
  caml_failwith("link_fd: only on linux");
}

#endif
