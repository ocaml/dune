#if defined(__APPLE__)
#ifndef _DARWIN_C_SOURCE
#define _DARWIN_C_SOURCE 1
#endif
#endif

#if !defined(_WIN32) \
    && !defined(__APPLE__) \
    && !defined(__FreeBSD__) \
    && !defined(__NetBSD__) \
    && !defined(__OpenBSD__) \
    && !defined(__DragonFly__)
#ifndef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 200809L
#endif
#endif

#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/osdeps.h>
#include <caml/threads.h>
#include <caml/unixsupport.h>

#include <sys/stat.h>

#include "dune_clock.h"

CAMLprim value dune_clock_gettime_realtime(value v_unit) {
  (void)v_unit;
  return Val_long(dune_clock_gettime_ns());
}

#ifdef _WIN32
typedef struct _stati64 dune_time_stat_buf;
#else
typedef struct stat dune_time_stat_buf;
#endif

static int64_t dune_time_stat_timestamp_ns(int64_t sec, int64_t nsec)
{
  return (sec * 1000000000LL) + nsec;
}

#if defined(_WIN32) || defined(__HAIKU__)
#define DUNE_TIME_STAT_TIMESTAMP_NS(stat, prefix) \
  dune_time_stat_timestamp_ns((int64_t) (stat)->st_##prefix##time, 0)
#elif defined(__APPLE__) || defined(__FreeBSD__) || defined(__NetBSD__) \
   || defined(__OpenBSD__) || defined(__DragonFly__)
#define DUNE_TIME_STAT_TIMESTAMP_NS(stat, prefix) \
  dune_time_stat_timestamp_ns( \
    (int64_t) (stat)->st_##prefix##timespec.tv_sec, \
    (int64_t) (stat)->st_##prefix##timespec.tv_nsec)
#else
#define DUNE_TIME_STAT_TIMESTAMP_NS(stat, prefix) \
  dune_time_stat_timestamp_ns( \
    (int64_t) (stat)->st_##prefix##tim.tv_sec, \
    (int64_t) (stat)->st_##prefix##tim.tv_nsec)
#endif

static int64_t dune_time_stat_mtime_ns(const dune_time_stat_buf *stat)
{
  return DUNE_TIME_STAT_TIMESTAMP_NS(stat, m);
}

static int64_t dune_time_stat_ctime_ns(const dune_time_stat_buf *stat)
{
  return DUNE_TIME_STAT_TIMESTAMP_NS(stat, c);
}

static value dune_time_stat_file_kind(int mode)
{
#ifdef _WIN32
  if ((mode & _S_IFMT) == _S_IFDIR) return Val_int(1);
  if ((mode & _S_IFMT) == _S_IFCHR) return Val_int(2);
  if ((mode & _S_IFMT) == _S_IFIFO) return Val_int(5);
  return Val_int(0);
#else
  if (S_ISDIR(mode)) return Val_int(1);
  if (S_ISCHR(mode)) return Val_int(2);
#ifdef S_ISBLK
  if (S_ISBLK(mode)) return Val_int(3);
#endif
#ifdef S_ISLNK
  if (S_ISLNK(mode)) return Val_int(4);
#endif
  if (S_ISFIFO(mode)) return Val_int(5);
#ifdef S_ISSOCK
  if (S_ISSOCK(mode)) return Val_int(6);
#endif
  return Val_int(0);
#endif
}

static value dune_time_alloc_stat(const dune_time_stat_buf *stat,
                                  int64_t mtime, int64_t ctime)
{
  CAMLparam0();
  CAMLlocal1(v_stat);
  v_stat = caml_alloc_small(7, 0);
  Field(v_stat, 0) = Val_long(mtime);
  Field(v_stat, 1) = Val_long(ctime);
  Field(v_stat, 2) = Val_long(stat->st_size);
  Field(v_stat, 3) = Val_long(stat->st_mode & 07777);
  Field(v_stat, 4) = dune_time_stat_file_kind(stat->st_mode);
  Field(v_stat, 5) = Val_long(stat->st_dev);
  Field(v_stat, 6) = Val_long(stat->st_ino);
  CAMLreturn(v_stat);
}

#ifdef _WIN32
/* Leaves [ns] alone if the file system does not support the timestamp, in which
   case [time] is zero. */
static void dune_time_filetime_ns(FILETIME time, int64_t *ns)
{
  int64_t t = ((int64_t) time.dwHighDateTime << 32) | time.dwLowDateTime;
  if (t != 0) *ns = (t - SEC_TO_UNIX_EPOCH * 10000000LL) * 100;
}

/* [_stati64] rounds timestamps down to seconds. */
static void dune_time_precise_timestamps(const char_os *path, int64_t *mtime,
                                         int64_t *ctime)
{
  BY_HANDLE_FILE_INFORMATION info;
  HANDLE handle = CreateFileW(
      path, FILE_READ_ATTRIBUTES,
      FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL,
      OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, NULL);
  if (handle == INVALID_HANDLE_VALUE) return;
  if (GetFileInformationByHandle(handle, &info)) {
    dune_time_filetime_ns(info.ftLastWriteTime, mtime);
    dune_time_filetime_ns(info.ftCreationTime, ctime);
  }
  CloseHandle(handle);
}
#endif

CAMLprim value dune_stat(value v_path) {
  CAMLparam1(v_path);
  caml_unix_check_path(v_path, "stat");
  char_os *path = caml_stat_strdup_to_os(String_val(v_path));
  dune_time_stat_buf statbuf;
  int64_t mtime = 0, ctime = 0;
  int rc;
  caml_release_runtime_system();
  rc = stat_os(path, &statbuf);
  if (rc != -1) {
    mtime = dune_time_stat_mtime_ns(&statbuf);
    ctime = dune_time_stat_ctime_ns(&statbuf);
#ifdef _WIN32
    dune_time_precise_timestamps(path, &mtime, &ctime);
#endif
  }
  caml_acquire_runtime_system();
  caml_stat_free(path);
  if (rc == -1) {
    uerror("stat", v_path);
  }
  CAMLreturn(dune_time_alloc_stat(&statbuf, mtime, ctime));
}
