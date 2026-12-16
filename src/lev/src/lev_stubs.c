#include "ev.h"

#include <stdbool.h>
#include <stdint.h>

#include <errno.h>
#include <string.h>
#if _WIN32
#include <stdio.h>
#include <stdlib.h>
#endif
#if EV_CHILD_ENABLE
#include <sys/wait.h>
#endif
#define TAG_WEXITED 0
#define TAG_WSIGNALED 1
#define TAG_WSTOPPED 2

#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>
#include <caml/unixsupport.h>
#include <caml/version.h>
#if OCAML_VERSION >= 50000
#include <caml/camlatomic.h>
#endif

#if _WIN32
#define FD_val(value) win_CRT_fd_of_filedescr(value)
#else
#define FD_val(value) Int_val(value)
#endif

#if _WIN32
static void strip_trailing_crlf(char *message) {
  size_t len = strlen(message);
  while (len > 0 && (message[len - 1] == '\r' || message[len - 1] == '\n')) {
    message[--len] = '\0';
  }
}

static void lev_syserr_cb(const char *msg) EV_NOEXCEPT {
  int saved_errno = errno;
  int saved_wsa_error = WSAGetLastError();

  if (msg == NULL) {
    msg = "(libev) system error";
  }

  fprintf(stderr, "%s: errno=%d (%s)", msg, saved_errno, strerror(saved_errno));
  fprintf(stderr, ", WSAGetLastError=%d", saved_wsa_error);

  if (saved_wsa_error != 0) {
    LPSTR message = NULL;
    DWORD len = FormatMessageA(
        FORMAT_MESSAGE_ALLOCATE_BUFFER | FORMAT_MESSAGE_FROM_SYSTEM |
            FORMAT_MESSAGE_IGNORE_INSERTS,
        NULL, (DWORD)saved_wsa_error,
        MAKELANGID(LANG_NEUTRAL, SUBLANG_DEFAULT), (LPSTR)&message, 0, NULL);
    if (len != 0 && message != NULL) {
      strip_trailing_crlf(message);
      fprintf(stderr, " (%s)", message);
      LocalFree(message);
    }
  }

  fprintf(stderr, "\n");
  abort();
}

static void setup_syserr_cb(void) { ev_set_syserr_cb(lev_syserr_cb); }
#else
static void setup_syserr_cb(void) {}
#endif

struct lev_watcher_handle {
  struct ev_watcher *watcher;
  uint64_t id;
};

#define Ev_val(__typ, __v) *(struct __typ **)Data_custom_val(__v)
#define Lev_watcher_handle_val(v)                                              \
  ((struct lev_watcher_handle *)Data_custom_val(v))
#define Ev_watcher_val(v) (Lev_watcher_handle_val(v)->watcher)
#define Ev_io_val(v) *(struct ev_io **)Data_custom_val(v)
#define Ev_child_val(v) *(struct ev_child **)Data_custom_val(v)
#define Ev_timer_val(v) *(struct ev_timer **)Data_custom_val(v)
#define Ev_periodic_val(v) *(struct ev_periodic **)Data_custom_val(v)
#define Ev_cleanup_val(v) *(struct ev_cleanup **)Data_custom_val(v)

#define DEF_CONST(__name, __value)                                             \
  CAMLprim value __name(value v_unit) {                                        \
    CAMLparam1(v_unit);                                                        \
    CAMLreturn(Val_long(__value));                                             \
  }

CAMLextern int caml_convert_signal_number(int);
CAMLextern int caml_rev_convert_signal_number(int);

DEF_CONST(lev_loop_break_cancel_code, EVBREAK_CANCEL)
DEF_CONST(lev_loop_break_one_code, EVBREAK_ONE)
DEF_CONST(lev_loop_break_all_code, EVBREAK_ALL)

DEF_CONST(lev_loop_run_once, EVRUN_ONCE)
DEF_CONST(lev_loop_run_nowait, EVRUN_NOWAIT)

DEF_CONST(lev_io_read_code, EV_READ)
DEF_CONST(lev_io_write_code, EV_WRITE)

DEF_CONST(lev_backend_poll, EVBACKEND_POLL)
DEF_CONST(lev_backend_select, EVBACKEND_SELECT)
DEF_CONST(lev_backend_epoll, EVBACKEND_EPOLL)
DEF_CONST(lev_backend_kqueue, EVBACKEND_KQUEUE)
DEF_CONST(lev_backend_devpoll, EVBACKEND_DEVPOLL)
DEF_CONST(lev_backend_port, EVBACKEND_PORT)
DEF_CONST(lev_backend_linuxaio, EVBACKEND_LINUXAIO)
DEF_CONST(lev_backend_iouring, EVBACKEND_IOURING)

DEF_CONST(lev_loop_flags_auto, EVFLAG_AUTO)
DEF_CONST(lev_loop_flags_noenv, EVFLAG_NOENV)
DEF_CONST(lev_loop_flags_forkcheck, EVFLAG_FORKCHECK)
DEF_CONST(lev_loop_flags_noinotify, EVFLAG_NOINOTIFY)
DEF_CONST(lev_loop_flags_signalfd, EVFLAG_SIGNALFD)
DEF_CONST(lev_loop_flags_nosigmask, EVFLAG_NOSIGMASK)
DEF_CONST(lev_loop_flags_notimerfd, EVFLAG_NOTIMERFD)

#define DEF_BACKEND_SET(__name, __value)                                       \
  CAMLprim value lev_backend_##__name(value v_unit) {                          \
    CAMLparam1(v_unit);                                                        \
    CAMLreturn(Val_int(__value()));                                            \
  }

DEF_BACKEND_SET(supported, ev_supported_backends)
DEF_BACKEND_SET(recommended, ev_recommended_backends)
DEF_BACKEND_SET(embeddable, ev_embeddable_backends)

static const ev_tstamp lev_ns_per_second = 1000000000.0;

static ev_tstamp lev_time_to_seconds(value v_time) {
  return ((ev_tstamp)Long_val(v_time)) / lev_ns_per_second;
}

static ev_tstamp lev_span_to_seconds(value v_span) {
  return ((ev_tstamp)Long_val(v_span)) / lev_ns_per_second;
}

static value lev_time_of_seconds(ev_tstamp seconds) {
  return Val_long((intnat)(seconds * lev_ns_per_second));
}

static value lev_span_of_seconds(ev_tstamp seconds) {
  return Val_long((intnat)(seconds * lev_ns_per_second));
}

struct lev_loop {
  struct ev_loop *loop;
  uint64_t id;
  uint64_t default_generation;
  bool is_default;
  bool destroying;
};

#define Lev_loop_val(v) ((struct lev_loop *)Data_custom_val(v))

static uint64_t lev_default_loop_id = 0;
static uint64_t lev_default_loop_generation = 0;
static bool lev_default_loop_destroying = false;

static int compare_loops(value a, value b) {
  uint64_t left = Lev_loop_val(a)->id;
  uint64_t right = Lev_loop_val(b)->id;
  return left < right ? -1 : left > right;
}

static intnat hash_loop(value v_loop) {
  return (intnat)Lev_loop_val(v_loop)->id;
}

static struct custom_operations loop_ops = {
    "lev.loop",
    custom_finalize_default,
    compare_loops,
    hash_loop,
    custom_serialize_default,
    custom_deserialize_default,
    custom_compare_ext_default,
    custom_fixed_length_default};

static bool lev_loop_is_alive(value v_loop) {
  struct lev_loop *l = Lev_loop_val(v_loop);
  if (l->loop == NULL) {
    return false;
  }
  if (l->is_default &&
      (ev_default_loop_uc_() != l->loop ||
       l->default_generation != lev_default_loop_generation)) {
    l->loop = NULL;
    return false;
  }
  return true;
}

static struct ev_loop *lev_loop_val(value v_loop) {
  if (!lev_loop_is_alive(v_loop)) {
    caml_invalid_argument("Lev.Loop: loop has been destroyed");
  }
  return Lev_loop_val(v_loop)->loop;
}

struct lev_watcher_meta {
  value data;
  value v_loop;
  struct ev_loop *loop;
};

static void lev_set_watcher_loop(ev_watcher *w, struct ev_loop *ev,
                                 value v_ev) {
  struct lev_watcher_meta *meta = (struct lev_watcher_meta *)w->data;
  meta->loop = ev;
  caml_modify_generational_global_root(&meta->v_loop, v_ev);
}

static ev_watcher *lev_watcher_val(value v_w) {
  ev_watcher *w = Ev_watcher_val(v_w);
  if (w == NULL) {
    caml_invalid_argument("Lev.Watcher: watcher has been destroyed");
  }
  return w;
}

static void lev_check_watcher_loop(ev_watcher *w, struct ev_loop *loop) {
  struct lev_watcher_meta *meta = (struct lev_watcher_meta *)w->data;
  if (ev_is_active(w) || ev_is_pending(w)) {
    if (meta->v_loop != Val_unit && !lev_loop_is_alive(meta->v_loop)) {
      caml_invalid_argument("Lev.Loop: loop has been destroyed");
    }
    if (meta->loop != loop) {
      caml_invalid_argument(
          "Lev.Watcher: watcher is associated with a different loop");
    }
  }
}

#define DEF_STOP(__name)                                                       \
  CAMLprim value lev_##__name##_stop(value v_w, value v_ev) {                  \
    CAMLparam2(v_w, v_ev);                                                     \
    ev_##__name *w = (ev_##__name *)lev_watcher_val(v_w);                      \
    struct ev_loop *ev = lev_loop_val(v_ev);                                   \
    lev_check_watcher_loop((ev_watcher *)w, ev);                               \
    ev_##__name##_stop(ev, w);                                                 \
    CAMLreturn(Val_unit);                                                      \
  }

DEF_STOP(cleanup)
DEF_STOP(io)
DEF_STOP(timer)
DEF_STOP(periodic)
DEF_STOP(signal)
DEF_STOP(stat)
DEF_STOP(embed)
DEF_STOP(idle)
DEF_STOP(check)
DEF_STOP(async)
DEF_STOP(prepare)
#if EV_CHILD_ENABLE
DEF_STOP(child)
#else
CAMLprim value lev_child_stop(value v_w, value v_ev) {
  caml_failwith("unimplemented");
}
#endif

#if defined(_MSC_VER)
#define LEV_THREAD_LOCAL __declspec(thread)
#elif defined(__STDC_VERSION__) && __STDC_VERSION__ >= 201112L &&              \
    !defined(__STDC_NO_THREADS__)
#define LEV_THREAD_LOCAL _Thread_local
#else
#define LEV_THREAD_LOCAL __thread
#endif

struct lev_exn_ctx {
  struct lev_exn_ctx *prev;
  struct ev_loop *loop;
  value *exn;
  const char *invalid_arg;
  bool has_exn;
  bool should_break;
};

static LEV_THREAD_LOCAL struct lev_exn_ctx *lev_current_exn_ctx = NULL;

static void lev_break_exn_ctx(struct lev_exn_ctx *ctx, struct ev_loop *loop) {
  if (!ctx->should_break) {
    return;
  }
  if (loop != NULL) {
    ev_break(loop, EVBREAK_ONE);
  }
  if (ctx->loop != NULL && ctx->loop != loop) {
    ev_break(ctx->loop, EVBREAK_ONE);
  }
}

static void lev_record_exn(struct ev_loop *loop, value exn) {
  struct lev_exn_ctx *ctx = lev_current_exn_ctx;
  if (ctx != NULL) {
    if (!ctx->has_exn && ctx->invalid_arg == NULL) {
      *(ctx->exn) = exn;
      ctx->has_exn = true;
    }
    lev_break_exn_ctx(ctx, loop);
  } else {
    caml_raise(exn);
  }
}

static void lev_record_invalid_arg(struct ev_loop *loop, const char *msg) {
  struct lev_exn_ctx *ctx = lev_current_exn_ctx;
  if (ctx != NULL) {
    if (!ctx->has_exn && ctx->invalid_arg == NULL) {
      ctx->invalid_arg = msg;
    }
    lev_break_exn_ctx(ctx, loop);
  } else {
    caml_invalid_argument(msg);
  }
}

static void lev_handle_callback_result(struct ev_loop *loop, value res) {
  if (Is_exception_result(res)) {
    lev_record_exn(loop, Extract_exception(res));
  }
}

static void lev_raise_if_exn(struct lev_exn_ctx *ctx) {
  if (ctx->has_exn) {
    caml_raise(*(ctx->exn));
  }
  if (ctx->invalid_arg != NULL) {
    caml_invalid_argument(ctx->invalid_arg);
  }
}

#define DEF_START(__name)                                                      \
  CAMLprim value lev_##__name##_start(value v_w, value v_ev) {                 \
    CAMLparam2(v_w, v_ev);                                                     \
    ev_##__name *w = (ev_##__name *)lev_watcher_val(v_w);                      \
    struct ev_loop *ev = lev_loop_val(v_ev);                                   \
    lev_check_watcher_loop((ev_watcher *)w, ev);                               \
    lev_set_watcher_loop((ev_watcher *)w, ev, v_ev);                           \
    ev_##__name##_start(ev, w);                                                \
    CAMLreturn(Val_unit);                                                      \
  }

DEF_START(cleanup)
DEF_START(io)
DEF_START(timer)
DEF_START(signal)
DEF_START(stat)
DEF_START(idle)
DEF_START(check)
DEF_START(async)
DEF_START(prepare)
#if EV_CHILD_ENABLE
DEF_START(child)
#else
CAMLprim value lev_child_start(value v_w, value v_ev) {
  caml_failwith("unimplemented");
}
#endif

// TODO garbage collect loops themselves

#if OCAML_VERSION >= 50000
static atomic_uintnat lev_next_handle_id = 0;
static uint64_t lev_alloc_handle_id(void) {
  return (uint64_t)(atomic_fetch_add_explicit(&lev_next_handle_id, 1,
                                              memory_order_relaxed) +
                    1);
}
#else
static uint64_t lev_next_handle_id = 0;
static uint64_t lev_alloc_handle_id(void) { return ++lev_next_handle_id; }
#endif

static int compare_watchers(value a, value b) {
  uint64_t left = Lev_watcher_handle_val(a)->id;
  uint64_t right = Lev_watcher_handle_val(b)->id;
  return left < right ? -1 : left > right;
}

static intnat hash_watcher(value watcher) {
  return (intnat)Lev_watcher_handle_val(watcher)->id;
}

#define LEV_WATCHER_BOX(__name)                                                \
  struct lev_##__name {                                                        \
    ev_##__name ev;                                                            \
    struct lev_watcher_meta meta;                                              \
  };

LEV_WATCHER_BOX(io);
LEV_WATCHER_BOX(timer);
LEV_WATCHER_BOX(periodic);
LEV_WATCHER_BOX(cleanup);
LEV_WATCHER_BOX(async);
LEV_WATCHER_BOX(check);
LEV_WATCHER_BOX(prepare);
LEV_WATCHER_BOX(idle);
LEV_WATCHER_BOX(signal);
LEV_WATCHER_BOX(embed);
#if EV_CHILD_ENABLE
LEV_WATCHER_BOX(child);
#endif
#ifndef _WIN32
struct lev_stat {
  ev_stat ev;
  struct lev_watcher_meta meta;
  char path[1];
};
#endif

static struct custom_operations watcher_ops = {
    "lev.watcher",
    custom_finalize_default,
    compare_watchers,
    hash_watcher,
    custom_serialize_default,
    custom_deserialize_default,
    custom_compare_ext_default,
    custom_fixed_length_default};

static value lev_alloc_watcher_custom(void) {
  value v_w =
      caml_alloc_custom(&watcher_ops, sizeof(struct lev_watcher_handle), 0, 1);
  struct lev_watcher_handle *h = Lev_watcher_handle_val(v_w);
  h->watcher = NULL;
  h->id = lev_alloc_handle_id();
  return v_w;
}

static value lev_alloc_pair(value v0, value v1) {
  CAMLparam2(v0, v1);
  value v = caml_alloc_small(2, 0);
  Field(v, 0) = v0;
  Field(v, 1) = v1;
  CAMLreturn(v);
}

static value lev_alloc_triple(value v0, value v1, value v2) {
  CAMLparam3(v0, v1, v2);
  value v = caml_alloc_small(3, 0);
  Field(v, 0) = v0;
  Field(v, 1) = v1;
  Field(v, 2) = v2;
  CAMLreturn(v);
}

static void lev_attach_meta(ev_watcher *w, struct lev_watcher_meta *meta,
                            value v_data) {
  meta->data = v_data;
  meta->v_loop = Val_unit;
  meta->loop = NULL;
  w->data = meta;
  caml_register_generational_global_root(&meta->data);
  caml_register_generational_global_root(&meta->v_loop);
}

static struct ev_loop *lev_embeddable_loop_val(value v_loop) {
  struct ev_loop *loop = lev_loop_val(v_loop);
  if (!(ev_backend(loop) & ev_embeddable_backends())) {
    caml_invalid_argument("Lev.Embed.create: loop backend is not embeddable");
  }
  return loop;
}

#if defined(EV_NSIG)
#define LEV_NSIG (EV_NSIG)
#elif defined(NSIG)
#define LEV_NSIG (NSIG)
#elif defined(_NSIG)
#define LEV_NSIG (_NSIG)
#elif defined(SIGMAX)
#define LEV_NSIG (SIGMAX + 1)
#elif defined(SIG_MAX)
#define LEV_NSIG (SIG_MAX + 1)
#elif defined(_SIG_MAX)
#define LEV_NSIG (_SIG_MAX + 1)
#elif defined(MAXSIG)
#define LEV_NSIG (MAXSIG + 1)
#elif defined(MAX_SIG)
#define LEV_NSIG (MAX_SIG + 1)
#elif defined(SIGARRAYSIZE)
#define LEV_NSIG (SIGARRAYSIZE)
#elif defined(_sys_nsig)
#define LEV_NSIG (_sys_nsig)
#else
#define LEV_NSIG (8 * (int)sizeof(sigset_t) + 1)
#endif

static int lev_convert_signal(value v_signal) {
  int signal = caml_convert_signal_number(Int_val(v_signal));
  if (signal <= 0 || signal >= LEV_NSIG) {
    caml_invalid_argument("Lev: invalid signal number");
  }
  return signal;
}

CAMLprim value lev_version(value v_unit) {
  CAMLparam1(v_unit);
  CAMLlocal1(v_version);
  int major = ev_version_major();
  int minor = ev_version_minor();
  v_version = caml_alloc(2, 0);
  Store_field(v_version, 0, Val_int(major));
  Store_field(v_version, 1, Val_int(minor));
  CAMLreturn(v_version);
}

static void release_lock(EV_P) {
  int saved_errno = errno;
#if _WIN32
  int saved_wsa_error = WSAGetLastError();
#endif
  caml_release_runtime_system();
#if _WIN32
  WSASetLastError(saved_wsa_error);
#endif
  errno = saved_errno;
}

static void acquire_lock(EV_P) {
  int saved_errno = errno;
#if _WIN32
  int saved_wsa_error = WSAGetLastError();
#endif
  caml_acquire_runtime_system();
#if _WIN32
  WSASetLastError(saved_wsa_error);
#endif
  errno = saved_errno;
}

static value lev_loop_create_common(value v_flags, bool is_default) {
  CAMLparam1(v_flags);
  CAMLlocal1(v_loop);
  if (is_default && lev_default_loop_destroying) {
    caml_invalid_argument(
        "Lev.Loop.default: default loop is being destroyed");
  }
  unsigned int flags = (unsigned int)Long_val(v_flags);
  v_loop = caml_alloc_custom(&loop_ops, sizeof(struct lev_loop), 0, 1);
  struct lev_loop *l = Lev_loop_val(v_loop);
  l->loop = NULL;
  l->id = 0;
  l->default_generation = 0;
  l->is_default = is_default;
  l->destroying = false;
  setup_syserr_cb();
  struct ev_loop *loop =
      is_default ? ev_default_loop(flags) : ev_loop_new(flags);
  if (!loop) {
    caml_failwith("unable to create loop");
  }
  ev_set_loop_release_cb(loop, &release_lock, &acquire_lock);
  l->loop = loop;
  if (is_default) {
    if (lev_default_loop_id == 0) {
      lev_default_loop_id = lev_alloc_handle_id();
    }
    l->id = lev_default_loop_id;
    l->default_generation = lev_default_loop_generation;
  } else {
    l->id = lev_alloc_handle_id();
  }
  CAMLreturn(v_loop);
}

CAMLprim value lev_loop_backend(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = lev_loop_val(v_loop);
  CAMLreturn(Val_int(ev_backend(loop)));
}

CAMLprim value lev_loop_depth(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = lev_loop_val(v_loop);
  CAMLreturn(Val_int(ev_depth(loop)));
}

CAMLprim value lev_loop_now_update(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = lev_loop_val(v_loop);
  ev_now_update(loop);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_loop_suspend(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = lev_loop_val(v_loop);
  ev_suspend(loop);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_loop_ref(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = lev_loop_val(v_loop);
  ev_ref(loop);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_loop_unref(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = lev_loop_val(v_loop);
  ev_unref(loop);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_loop_resume(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = lev_loop_val(v_loop);
  ev_resume(loop);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_loop_destroy(value v_loop) {
  CAMLparam1(v_loop);
  CAMLlocal1(v_exn);
  v_exn = Val_unit;
  struct ev_loop *loop = lev_loop_val(v_loop);
  struct lev_loop *l = Lev_loop_val(v_loop);
  bool is_default = l->is_default;
  if (l->destroying || (is_default && lev_default_loop_destroying)) {
    caml_invalid_argument("Lev.Loop.destroy: loop is already being destroyed");
  }
  if (ev_depth(loop) > 0) {
    caml_invalid_argument("Lev.Loop.destroy: cannot destroy loop while running");
  }
  l->destroying = true;
  if (is_default) {
    lev_default_loop_destroying = true;
  }
  struct lev_exn_ctx ctx = {
      .prev = lev_current_exn_ctx,
      .loop = loop,
      .exn = &v_exn,
      .invalid_arg = NULL,
      .has_exn = false,
      .should_break = false,
  };
  lev_current_exn_ctx = &ctx;
  ev_loop_destroy(loop);
  lev_current_exn_ctx = ctx.prev;
  l = Lev_loop_val(v_loop);
  l->loop = NULL;
  l->destroying = false;
  if (is_default) {
    lev_default_loop_id = 0;
    lev_default_loop_destroying = false;
    lev_default_loop_generation++;
  }
  lev_raise_if_exn(&ctx);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_loop_is_default(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = lev_loop_val(v_loop);
  CAMLreturn(Val_bool(ev_is_default_loop(loop)));
}

CAMLprim value lev_loop_break(value v_loop, value v_break) {
  CAMLparam2(v_loop, v_break);
  struct ev_loop *loop = lev_loop_val(v_loop);
  ev_break(loop, Int_val(v_break));
  CAMLreturn(Val_unit);
}

CAMLprim value lev_ev_default(value v_flags) {
  return lev_loop_create_common(v_flags, true);
}

CAMLprim value lev_ev_now(value v_ev) {
  CAMLparam1(v_ev);
  struct ev_loop *loop = lev_loop_val(v_ev);
  ev_tstamp now = ev_now(loop);
  CAMLreturn(lev_time_of_seconds(now));
}

CAMLprim value lev_sleep(value v_ts) {
  CAMLparam1(v_ts);
  ev_tstamp delay = lev_span_to_seconds(v_ts);
  caml_release_runtime_system();
  ev_sleep(delay);
  caml_acquire_runtime_system();
  CAMLreturn(Val_unit);
}

CAMLprim value lev_ev_create(value v_flags) {
  return lev_loop_create_common(v_flags, false);
}

CAMLprim value lev_ev_run(value v_ev, value v_run) {
  CAMLparam2(v_ev, v_run);
  CAMLlocal1(v_exn);
  v_exn = Val_unit;
  struct ev_loop *loop = lev_loop_val(v_ev);
  int run = Int_val(v_run);
  struct lev_exn_ctx ctx = {
      .prev = lev_current_exn_ctx,
      .loop = loop,
      .exn = &v_exn,
      .invalid_arg = NULL,
      .has_exn = false,
      .should_break = true,
  };
  lev_current_exn_ctx = &ctx;
  bool ret = ev_run(loop, run);
  lev_current_exn_ctx = ctx.prev;
  lev_raise_if_exn(&ctx);
  CAMLreturn(Val_bool(ret));
}

static void lev_io_cb(EV_P_ ev_io *w, int revents) {
  struct lev_watcher_meta *meta = (struct lev_watcher_meta *)w->data;
  value v_data = meta->data;
  value res = caml_callback3_exn(Field(v_data, 0), Field(v_data, 1),
                                 Field(v_data, 2),
                                 Val_int(revents & (EV_READ | EV_WRITE)));
  lev_handle_callback_result(EV_A, res);
}

static void lev_watcher_cb(EV_P_ ev_watcher *w, int revents) {
  (void)revents;
  struct lev_watcher_meta *meta = (struct lev_watcher_meta *)w->data;
  value v_data = meta->data;
  value res = caml_callback_exn(Field(v_data, 0), Field(v_data, 1));
  lev_handle_callback_result(EV_A, res);
}

#define DEF_WATCHER_CB(__name)                                                 \
  static void lev_##__name##_cb(EV_P_ ev_##__name *w, int revents) {           \
    lev_watcher_cb(EV_A_(ev_watcher *) w, revents);                            \
  }

DEF_WATCHER_CB(timer)
DEF_WATCHER_CB(periodic)
DEF_WATCHER_CB(cleanup)
DEF_WATCHER_CB(async)
DEF_WATCHER_CB(check)
DEF_WATCHER_CB(prepare)
DEF_WATCHER_CB(idle)
DEF_WATCHER_CB(signal)
DEF_WATCHER_CB(embed)
#ifndef _WIN32
DEF_WATCHER_CB(stat)
#endif

static ev_tstamp lev_periodic_reschedule_cb(ev_periodic *w, ev_tstamp now) {
  CAMLparam0();
  CAMLlocal1(v_res);
  struct lev_watcher_meta *meta = (struct lev_watcher_meta *)w->data;
  value v_data = meta->data;
  value v_now = lev_time_of_seconds(now);
  v_res = caml_callback2_exn(Field(v_data, 2), Field(v_data, 1), v_now);
  ev_tstamp result = now;
  if (Is_exception_result(v_res)) {
    lev_record_exn(meta->loop, Extract_exception(v_res));
  } else if (Long_val(v_res) < Long_val(v_now)) {
    lev_record_invalid_arg(
        meta->loop,
        "Lev.Periodic: reschedule callback returned time in the past");
  } else {
    result = lev_time_to_seconds(v_res);
    if (result < now) {
      result = now;
    }
  }
  CAMLdrop;
  return result;
}

CAMLprim value lev_io_fd(value v_io) {
  CAMLparam1(v_io);
  ev_io *io = (ev_io *)lev_watcher_val(v_io);
  struct lev_watcher_meta *meta = (struct lev_watcher_meta *)io->data;
  CAMLreturn(Field(meta->data, 2));
}

static int lev_io_flags_val(value v_flags) {
  int flags = Int_val(v_flags);
  if (flags & ~(EV_READ | EV_WRITE)) {
    caml_invalid_argument("Lev.Io: invalid event flags");
  }
  return flags;
}

CAMLprim value lev_io_create(value v_cb, value v_fd, value v_raw_fd,
                             value v_flags) {
  CAMLparam4(v_cb, v_fd, v_raw_fd, v_flags);
  CAMLlocal2(v_io, v_data);
  int fd = FD_val(v_raw_fd);
  if (fd < 0) {
    caml_invalid_argument("Lev.Io.create: invalid file descriptor");
  }
  int flags = lev_io_flags_val(v_flags);
  v_io = lev_alloc_watcher_custom();
  v_data = lev_alloc_triple(v_cb, v_io, v_fd);
  struct lev_io *box = caml_stat_alloc(sizeof(*box));
  ev_io_init(&box->ev, lev_io_cb, fd, flags);
  lev_attach_meta((ev_watcher *)&box->ev, &box->meta, v_data);
  Ev_watcher_val(v_io) = (ev_watcher *)&box->ev;
  CAMLreturn(v_io);
}

CAMLprim value lev_io_modify(value v_io, value v_flags) {
  CAMLparam2(v_io, v_flags);
  ev_io *io = (ev_io *)lev_watcher_val(v_io);
  if (ev_is_active(io)) {
    caml_invalid_argument("Lev.Io.modify: watcher must be stopped");
  }
  int flags = lev_io_flags_val(v_flags);
  io->events = (io->events & EV__IOFDSET) | flags;
  CAMLreturn(Val_unit);
}

CAMLprim value lev_timer_create(value v_cb, value v_after, value v_repeat) {
  CAMLparam3(v_cb, v_after, v_repeat);
  CAMLlocal2(v_timer, v_data);
  ev_tstamp after = lev_span_to_seconds(v_after);
  ev_tstamp repeat = lev_span_to_seconds(v_repeat);
  if (repeat < 0.) {
    caml_invalid_argument("Lev.Timer.create: negative repeat");
  }
  v_timer = lev_alloc_watcher_custom();
  v_data = lev_alloc_pair(v_cb, v_timer);
  struct lev_timer *box = caml_stat_alloc(sizeof(*box));
  ev_timer_init(&box->ev, lev_timer_cb, after, repeat);
  lev_attach_meta((ev_watcher *)&box->ev, &box->meta, v_data);
  Ev_watcher_val(v_timer) = (ev_watcher *)&box->ev;
  CAMLreturn(v_timer);
}

CAMLprim value lev_timer_remaining(value v_timer, value v_ev) {
  CAMLparam2(v_timer, v_ev);
  ev_timer *timer = (ev_timer *)lev_watcher_val(v_timer);
  struct ev_loop *ev = lev_loop_val(v_ev);
  lev_check_watcher_loop((ev_watcher *)timer, ev);
  CAMLreturn(lev_span_of_seconds(ev_timer_remaining(ev, timer)));
}

CAMLprim value lev_timer_again(value v_timer, value v_ev) {
  CAMLparam2(v_timer, v_ev);
  ev_timer *timer = (ev_timer *)lev_watcher_val(v_timer);
  struct ev_loop *ev = lev_loop_val(v_ev);
  lev_check_watcher_loop((ev_watcher *)timer, ev);
  lev_set_watcher_loop((ev_watcher *)timer, ev, v_ev);
  ev_timer_again(ev, timer);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_periodic_create_regular(value v_cb, value v_offset,
                                           value v_interval) {
  CAMLparam3(v_cb, v_offset, v_interval);
  CAMLlocal2(v_periodic, v_data);
  ev_tstamp offset = lev_time_to_seconds(v_offset);
  ev_tstamp interval = lev_span_to_seconds(v_interval);
  if (interval < 0.) {
    caml_invalid_argument("Lev.Periodic.create: negative interval");
  }
  v_periodic = lev_alloc_watcher_custom();
  v_data = lev_alloc_pair(v_cb, v_periodic);
  struct lev_periodic *box = caml_stat_alloc(sizeof(*box));
  ev_periodic_init(&box->ev, lev_periodic_cb, offset, interval, NULL);
  lev_attach_meta((ev_watcher *)&box->ev, &box->meta, v_data);
  Ev_watcher_val(v_periodic) = (ev_watcher *)&box->ev;
  CAMLreturn(v_periodic);
}

CAMLprim value lev_periodic_start(value v_w, value v_ev) {
  CAMLparam2(v_w, v_ev);
  CAMLlocal1(v_exn);
  v_exn = Val_unit;
  ev_periodic *w = (ev_periodic *)lev_watcher_val(v_w);
  struct ev_loop *ev = lev_loop_val(v_ev);
  lev_check_watcher_loop((ev_watcher *)w, ev);
  lev_set_watcher_loop((ev_watcher *)w, ev, v_ev);
  struct lev_exn_ctx ctx = {
      .prev = lev_current_exn_ctx,
      .loop = ev,
      .exn = &v_exn,
      .invalid_arg = NULL,
      .has_exn = false,
      .should_break = false,
  };
  lev_current_exn_ctx = &ctx;
  ev_periodic_start(ev, w);
  lev_current_exn_ctx = ctx.prev;
  if (ctx.has_exn || ctx.invalid_arg != NULL) {
    ev_periodic_stop(ev, w);
    lev_raise_if_exn(&ctx);
  }
  CAMLreturn(Val_unit);
}

CAMLprim value lev_periodic_create_custom(value v_cb, value v_reschedule) {
  CAMLparam2(v_cb, v_reschedule);
  CAMLlocal2(v_periodic, v_data);
  v_periodic = lev_alloc_watcher_custom();
  v_data = lev_alloc_triple(v_cb, v_periodic, v_reschedule);
  struct lev_periodic *box = caml_stat_alloc(sizeof(*box));
  ev_periodic_init(&box->ev, lev_periodic_cb, 0, 0, lev_periodic_reschedule_cb);
  lev_attach_meta((ev_watcher *)&box->ev, &box->meta, v_data);
  Ev_watcher_val(v_periodic) = (ev_watcher *)&box->ev;
  CAMLreturn(v_periodic);
}

#define DEF_SIMPLE_CREATE(__name)                                              \
  CAMLprim value lev_##__name##_create(value v_cb) {                           \
    CAMLparam1(v_cb);                                                          \
    CAMLlocal2(v_w, v_data);                                                   \
    v_w = lev_alloc_watcher_custom();                                          \
    v_data = lev_alloc_pair(v_cb, v_w);                                        \
    struct lev_##__name *box = caml_stat_alloc(sizeof(*box));                  \
    ev_##__name##_init(&box->ev, lev_##__name##_cb);                           \
    lev_attach_meta((ev_watcher *)&box->ev, &box->meta, v_data);               \
    Ev_watcher_val(v_w) = (ev_watcher *)&box->ev;                              \
    CAMLreturn(v_w);                                                           \
  }

DEF_SIMPLE_CREATE(cleanup)
DEF_SIMPLE_CREATE(async)
DEF_SIMPLE_CREATE(check)
DEF_SIMPLE_CREATE(prepare)
DEF_SIMPLE_CREATE(idle)

#if EV_CHILD_ENABLE
static void lev_child_cb(EV_P_ ev_child *w, int revents) {
  CAMLparam0();
  CAMLlocal1(v_status);
  (void)EV_A;
  (void)revents;
  int status = w->rstatus;
  if (WIFEXITED(status)) {
    v_status = caml_alloc_small(1, TAG_WEXITED);
    Field(v_status, 0) = Val_int(WEXITSTATUS(status));
  } else if (WIFSTOPPED(status)) {
    v_status = caml_alloc_small(1, TAG_WSTOPPED);
    Field(v_status, 0) =
        Val_int(caml_rev_convert_signal_number(WSTOPSIG(status)));
  } else {
    v_status = caml_alloc_small(1, TAG_WSIGNALED);
    Field(v_status, 0) =
        Val_int(caml_rev_convert_signal_number(WTERMSIG(status)));
  }
  struct lev_watcher_meta *meta = (struct lev_watcher_meta *)w->data;
  value v_data = meta->data;
  value res = caml_callback3_exn(Field(v_data, 0), Field(v_data, 1),
                                 Val_int(w->rpid), v_status);
  lev_handle_callback_result(EV_A, res);
  CAMLdrop;
}

CAMLprim value lev_child_create(value v_cb, value v_pid, value v_trace) {
  CAMLparam3(v_cb, v_pid, v_trace);
  CAMLlocal2(v_child, v_data);
  int pid = Int_val(v_pid);
  int trace = Int_val(v_trace);
  v_child = lev_alloc_watcher_custom();
  v_data = lev_alloc_pair(v_cb, v_child);
  struct lev_child *box = caml_stat_alloc(sizeof(*box));
  ev_child_init(&box->ev, lev_child_cb, pid, trace);
  lev_attach_meta((ev_watcher *)&box->ev, &box->meta, v_data);
  Ev_watcher_val(v_child) = (ev_watcher *)&box->ev;
  CAMLreturn(v_child);
}
#else
CAMLprim value lev_child_create(value v_cb, value v_pid, value v_trace) {
  caml_failwith("unimplemented");
}
#endif

static value lev_embed_other_val(ev_embed *embed) {
  struct lev_watcher_meta *meta = (struct lev_watcher_meta *)embed->data;
  return embed->cb == NULL ? meta->data : Field(meta->data, 2);
}

CAMLprim value lev_embed_start(value v_w, value v_ev) {
  CAMLparam2(v_w, v_ev);
  ev_embed *embed = (ev_embed *)lev_watcher_val(v_w);
  struct ev_loop *ev = lev_loop_val(v_ev);
  lev_check_watcher_loop((ev_watcher *)embed, ev);
  (void)lev_loop_val(lev_embed_other_val(embed));
  lev_set_watcher_loop((ev_watcher *)embed, ev, v_ev);
  ev_embed_start(ev, embed);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_embed_sweep(value v_embed, value v_loop) {
  CAMLparam2(v_loop, v_embed);
  CAMLlocal1(v_exn);
  v_exn = Val_unit;
  struct ev_loop *loop = lev_loop_val(v_loop);
  ev_embed *embed = (ev_embed *)lev_watcher_val(v_embed);
  lev_check_watcher_loop((ev_watcher *)embed, loop);
  struct ev_loop *other = lev_loop_val(lev_embed_other_val(embed));
  struct lev_exn_ctx ctx = {
      .prev = lev_current_exn_ctx,
      .loop = other,
      .exn = &v_exn,
      .invalid_arg = NULL,
      .has_exn = false,
      .should_break = true,
  };
  lev_current_exn_ctx = &ctx;
  ev_embed_sweep(loop, embed);
  lev_current_exn_ctx = ctx.prev;
  lev_raise_if_exn(&ctx);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_feed_signal(value v_signal) {
  CAMLparam1(v_signal);
  int signal = lev_convert_signal(v_signal);
  ev_feed_signal(signal);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_loop_feed_signal_event(value v_loop, value v_signal) {
  CAMLparam2(v_loop, v_signal);
  int signal = lev_convert_signal(v_signal);
  struct ev_loop *loop = lev_loop_val(v_loop);
  ev_feed_signal_event(loop, signal);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_signal_create(value v_cb, value v_signal) {
  CAMLparam2(v_cb, v_signal);
  CAMLlocal2(v_w, v_data);
  int signal = lev_convert_signal(v_signal);
  v_w = lev_alloc_watcher_custom();
  v_data = lev_alloc_pair(v_cb, v_w);
  struct lev_signal *box = caml_stat_alloc(sizeof(*box));
  ev_signal_init(&box->ev, lev_signal_cb, signal);
  lev_attach_meta((ev_watcher *)&box->ev, &box->meta, v_data);
  Ev_watcher_val(v_w) = (ev_watcher *)&box->ev;
  CAMLreturn(v_w);
}

CAMLprim value lev_async_send(value v_async, value v_loop) {
  CAMLparam2(v_loop, v_async);
  struct ev_loop *loop = lev_loop_val(v_loop);
  ev_async *async = (ev_async *)lev_watcher_val(v_async);
  lev_check_watcher_loop((ev_watcher *)async, loop);
  ev_async_send(loop, async);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_async_pending(value v_async) {
  CAMLparam1(v_async);
  ev_async *async = (ev_async *)lev_watcher_val(v_async);
  CAMLreturn(Val_bool(ev_async_pending(async)));
}

CAMLprim value lev_embed_create_automatic(value v_loop) {
  CAMLparam1(v_loop);
  CAMLlocal1(v_w);
  struct ev_loop *loop = lev_embeddable_loop_val(v_loop);
  v_w = lev_alloc_watcher_custom();
  struct lev_embed *box = caml_stat_alloc(sizeof(*box));
  ev_embed_init(&box->ev, NULL, loop);
  lev_attach_meta((ev_watcher *)&box->ev, &box->meta, v_loop);
  Ev_watcher_val(v_w) = (ev_watcher *)&box->ev;
  CAMLreturn(v_w);
}

CAMLprim value lev_embed_create_manual(value v_cb, value v_loop) {
  CAMLparam2(v_cb, v_loop);
  CAMLlocal2(v_w, v_data);
  struct ev_loop *loop = lev_embeddable_loop_val(v_loop);
  v_w = lev_alloc_watcher_custom();
  v_data = lev_alloc_triple(v_cb, v_w, v_loop);
  struct lev_embed *box = caml_stat_alloc(sizeof(*box));
  ev_embed_init(&box->ev, lev_embed_cb, loop);
  lev_attach_meta((ev_watcher *)&box->ev, &box->meta, v_data);
  Ev_watcher_val(v_w) = (ev_watcher *)&box->ev;
  CAMLreturn(v_w);
}

CAMLprim value lev_watcher_is_active(value v_w) {
  CAMLparam1(v_w);
  ev_watcher *w = lev_watcher_val(v_w);
  CAMLreturn(Val_bool(ev_is_active(w)));
}

CAMLprim value lev_watcher_is_pending(value v_w) {
  CAMLparam1(v_w);
  ev_watcher *w = lev_watcher_val(v_w);
  CAMLreturn(Val_bool(ev_is_pending(w)));
}

CAMLprim value lev_watcher_destroy(value v_w) {
  CAMLparam1(v_w);
  ev_watcher *w = lev_watcher_val(v_w);
  struct lev_watcher_meta *meta = (struct lev_watcher_meta *)w->data;
  bool loop_alive =
      meta->v_loop != Val_unit && lev_loop_is_alive(meta->v_loop);
  if (loop_alive && (ev_is_active(w) || ev_is_pending(w))) {
    caml_invalid_argument(
        "Lev.Watcher.destroy: watcher is active or pending");
  }
  caml_remove_generational_global_root(&meta->v_loop);
  caml_remove_generational_global_root(&meta->data);
  Ev_watcher_val(v_w) = NULL;
  caml_stat_free(w);
  CAMLreturn(Val_unit);
}

#ifdef _WIN32

CAMLprim value lev_stat_create(value v_cb, value v_path, value v_interval) {
  caml_failwith("unimplemented on windows");
}

CAMLprim value lev_stat_stat(value v_w) {
  caml_failwith("unimplemented on windows");
}

#else

CAMLprim value lev_stat_create(value v_cb, value v_path, value v_interval) {
  CAMLparam3(v_cb, v_path, v_interval);
  CAMLlocal2(v_w, v_data);
  if (!caml_string_is_c_safe(v_path)) {
    caml_invalid_argument("Lev.Stat.create: path contains null byte");
  }
  size_t path_len = caml_string_length(v_path);
  ev_tstamp interval = lev_span_to_seconds(v_interval);
  v_w = lev_alloc_watcher_custom();
  v_data = lev_alloc_pair(v_cb, v_w);
  struct lev_stat *box = caml_stat_alloc(sizeof(*box) + path_len);
  memcpy(box->path, String_val(v_path), path_len);
  box->path[path_len] = '\0';
  ev_stat_init(&box->ev, lev_stat_cb, box->path, interval);
  lev_attach_meta((ev_watcher *)&box->ev, &box->meta, v_data);
  Ev_watcher_val(v_w) = (ev_watcher *)&box->ev;
  CAMLreturn(v_w);
}

static const int file_kind_table[] = {S_IFREG, S_IFDIR, S_IFCHR, S_IFBLK,
                                      S_IFLNK, S_IFIFO, S_IFSOCK};

static value cst_to_constr(int n, const int *tbl, int size, int deflt) {
  for (int i = 0; i < size; i++)
    if (n == tbl[i])
      return Val_int(i);
  return Val_int(deflt);
}

CAMLprim value lev_stat_stat(value v_w) {
  CAMLparam1(v_w);
  CAMLlocal4(v_atime, v_mtime, v_ctime, v);
  ev_stat *watcher_stat = (ev_stat *)lev_watcher_val(v_w);
  ev_statdata *stat = &watcher_stat->attr;

  v_atime = caml_copy_double((double)stat->st_atime);
  v_mtime = caml_copy_double((double)stat->st_mtime);
  v_ctime = caml_copy_double((double)stat->st_ctime);

  v = caml_alloc_small(12, 0);
  Field(v, 0) = Val_int(stat->st_dev);
  Field(v, 1) = Val_int(stat->st_ino);
  Field(v, 2) = cst_to_constr(stat->st_mode & S_IFMT, file_kind_table,
                              sizeof(file_kind_table) / sizeof(int), 0);
  Field(v, 3) = Val_int(stat->st_mode & 07777);
  Field(v, 4) = Val_int(stat->st_nlink);
  Field(v, 5) = Val_int(stat->st_uid);
  Field(v, 6) = Val_int(stat->st_gid);
  Field(v, 7) = Val_int(stat->st_rdev);
  Field(v, 8) = Val_int(stat->st_size);
  Field(v, 9) = v_atime;
  Field(v, 10) = v_mtime;
  Field(v, 11) = v_ctime;
  CAMLreturn(v);
}

#endif
