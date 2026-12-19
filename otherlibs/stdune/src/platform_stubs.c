#include <caml/mlvalues.h>

/* Must match constructor order of Platform.OS.t in platform.ml. */
enum stdune_os {
  STDUNE_OS_DARWIN = 0,
  STDUNE_OS_LINUX = 1,
  STDUNE_OS_WINDOWS = 2,
  STDUNE_OS_FREEBSD = 3,
  STDUNE_OS_NETBSD = 4,
  STDUNE_OS_OPENBSD = 5,
  STDUNE_OS_DRAGONFLY = 6,
  STDUNE_OS_HAIKU = 7,
  STDUNE_OS_OTHER = 8
};

CAMLprim value stdune_os(value v_unit) {
  (void)v_unit;
#if defined(_WIN32)
  return Val_int(STDUNE_OS_WINDOWS);
#elif defined(__APPLE__)
  return Val_int(STDUNE_OS_DARWIN);
#elif defined(__linux__)
  return Val_int(STDUNE_OS_LINUX);
#elif defined(__FreeBSD__)
  return Val_int(STDUNE_OS_FREEBSD);
#elif defined(__NetBSD__)
  return Val_int(STDUNE_OS_NETBSD);
#elif defined(__OpenBSD__)
  return Val_int(STDUNE_OS_OPENBSD);
#elif defined(__DragonFly__)
  return Val_int(STDUNE_OS_DRAGONFLY);
#elif defined(__HAIKU__)
  return Val_int(STDUNE_OS_HAIKU);
#else
  return Val_int(STDUNE_OS_OTHER);
#endif
}
