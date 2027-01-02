#ifndef INCLUDE_features_h__
#define INCLUDE_features_h__

#include <stdint.h>

#define GIT_THREADS 1

#if defined(_WIN64) || defined(__LP64__) || \
    (defined(__SIZEOF_POINTER__) && __SIZEOF_POINTER__ == 8) || \
    (defined(INTPTR_MAX) && INTPTR_MAX == INT64_MAX)
# define GIT_ARCH_64 1
#else
# define GIT_ARCH_32 1
#endif

#if !defined(__ANDROID__)
# define GIT_USE_NSEC 1
#endif
#if defined(__APPLE__) || defined(__FreeBSD__) || defined(__OpenBSD__) || \
    defined(__NetBSD__) || defined(__DragonFly__)
# define GIT_USE_STAT_MTIMESPEC 1
#elif !defined(_WIN32) || defined(__CYGWIN__)
# define GIT_USE_STAT_MTIM 1
#endif

#define GIT_REGEX_NONE 1
#define GIT_DEPRECATE_HARD 1

#ifdef __FreeBSD__
# include <sys/param.h>
#endif

#if defined(__APPLE__) || defined(__DragonFly__) || \
    (defined(__FreeBSD__) && __FreeBSD_version < 1400000)
# define GIT_QSORT_BSD 1
#elif defined(_MSC_VER)
# define GIT_QSORT_MSC 1
#elif defined(__GLIBC__) || (defined(__FreeBSD__) && __FreeBSD_version >= 1400000)
# define GIT_QSORT_GNU 1
#endif

#if !defined(_WIN32) || defined(__CYGWIN__)
# define NO_READDIR_R 1
#endif

#define GIT_SHA1_COLLISIONDETECT 1
#define GIT_COMPRESSION_BUILTIN 1

#if defined(_WIN32) && !defined(__CYGWIN__)
# define GIT_IO_WSAPOLL 1
#else
# define GIT_IO_POLL 1
# define GIT_IO_SELECT 1
#endif

#endif
