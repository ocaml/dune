#if defined(__linux__)
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#elif defined(__APPLE__)
#ifndef _DARWIN_C_SOURCE
#define _DARWIN_C_SOURCE 1
#endif
#endif

#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/osdeps.h>
#include <caml/threads.h>
#include <caml/unixsupport.h>

#if defined(__linux__)
#include <errno.h>
#include <fcntl.h>
#include <sys/syscall.h>
#include <unistd.h>
#ifndef RENAME_NOREPLACE
#define RENAME_NOREPLACE (1 << 0)
#endif
#elif defined(__APPLE__)
#include <errno.h>
#include <stdio.h>
#elif defined(_WIN32)
#include <windows.h>
#endif

#define RENAME_OK 0
#define RENAME_ALREADY_EXISTS 1
#define RENAME_UNSUPPORTED 2

CAMLprim value stdune_rename_noreplace(value v_src, value v_dst) {
  CAMLparam2(v_src, v_dst);
#if defined(__linux__) && defined(SYS_renameat2)
  caml_unix_check_path(v_src, "renameat2");
  caml_unix_check_path(v_dst, "renameat2");
  char *src = caml_stat_strdup(String_val(v_src));
  char *dst = caml_stat_strdup(String_val(v_dst));
  long rc;
  caml_release_runtime_system();
  rc = syscall(SYS_renameat2, AT_FDCWD, src, AT_FDCWD, dst, RENAME_NOREPLACE);
  int saved_errno = errno;
  caml_acquire_runtime_system();
  caml_stat_free(src);
  caml_stat_free(dst);
  if (rc < 0) {
    if (saved_errno == EEXIST) {
      CAMLreturn(Val_int(RENAME_ALREADY_EXISTS));
    }
    if (saved_errno == ENOSYS || saved_errno == EINVAL ||
        saved_errno == EOPNOTSUPP) {
      CAMLreturn(Val_int(RENAME_UNSUPPORTED));
    }
    errno = saved_errno;
    uerror("renameat2", v_dst);
  }
  CAMLreturn(Val_int(RENAME_OK));
#elif defined(__APPLE__) && defined(RENAME_EXCL)
  caml_unix_check_path(v_src, "renamex_np");
  caml_unix_check_path(v_dst, "renamex_np");
  char *src = caml_stat_strdup(String_val(v_src));
  char *dst = caml_stat_strdup(String_val(v_dst));
  int rc;
  caml_release_runtime_system();
  rc = renamex_np(src, dst, RENAME_EXCL);
  int saved_errno = errno;
  caml_acquire_runtime_system();
  caml_stat_free(src);
  caml_stat_free(dst);
  if (rc < 0) {
    if (saved_errno == EEXIST) {
      CAMLreturn(Val_int(RENAME_ALREADY_EXISTS));
    }
    if (saved_errno == ENOTSUP || saved_errno == EINVAL) {
      CAMLreturn(Val_int(RENAME_UNSUPPORTED));
    }
    errno = saved_errno;
    uerror("renamex_np", v_dst);
  }
  CAMLreturn(Val_int(RENAME_OK));
#elif defined(_WIN32)
  caml_unix_check_path(v_src, "MoveFileEx");
  caml_unix_check_path(v_dst, "MoveFileEx");
  char_os *src = caml_stat_strdup_to_os(String_val(v_src));
  char_os *dst = caml_stat_strdup_to_os(String_val(v_dst));
  BOOL ok;
  DWORD err = 0;
  caml_release_runtime_system();
  ok = MoveFileExW(src, dst, 0);
  if (!ok) {
    err = GetLastError();
  }
  caml_acquire_runtime_system();
  caml_stat_free(src);
  caml_stat_free(dst);
  if (!ok) {
    if (err == ERROR_ALREADY_EXISTS || err == ERROR_FILE_EXISTS) {
      CAMLreturn(Val_int(RENAME_ALREADY_EXISTS));
    }
    win32_maperr(err);
    uerror("MoveFileEx", v_dst);
  }
  CAMLreturn(Val_int(RENAME_OK));
#else
  (void)v_src;
  (void)v_dst;
  CAMLreturn(Val_int(RENAME_UNSUPPORTED));
#endif
}
