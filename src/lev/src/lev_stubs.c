#include "ev.h"

#include <stdbool.h>
#include <stdint.h>

#include <errno.h>
#include <math.h>
#if _WIN32
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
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
#define CAML_INTERNALS
#include <caml/signals.h>
#undef CAML_INTERNALS
#include <caml/threads.h>
#include <caml/unixsupport.h>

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

#define Ev_val(__typ, __v) *(struct __typ **)Data_custom_val(__v)
#define Ev_watcher_val(v) *(struct ev_watcher **)Data_custom_val(v)
#define Ev_io_val(v) *(struct ev_io **)Data_custom_val(v)
#define Ev_child_val(v) *(struct ev_child **)Data_custom_val(v)
#define Ev_timer_val(v) *(struct ev_timer **)Data_custom_val(v)
#define Ev_periodic_val(v) *(struct ev_periodic **)Data_custom_val(v)
#define Ev_cleanup_val(v) *(struct ev_cleanup **)Data_custom_val(v)
#define Ev_loop_val(v) *(struct ev_loop **)Data_custom_val(v)

#define DEF_CONST(__name, __value)                                             \
  CAMLprim value __name(value v_unit) {                                        \
    CAMLparam1(v_unit);                                                        \
    CAMLreturn(Val_long(__value));                                             \
  }

#define DEF_BACKEND(__name, __value)                                           \
  CAMLprim value lev_backend_##__name(value v_unit) {                          \
    CAMLparam1(v_unit);                                                        \
    CAMLreturn(Val_long(__value));                                             \
  }

#define DEF_LOOP_FLAG(__name, __value)                                         \
  CAMLprim value lev_loop_flags_##__name(value v_unit) {                       \
    CAMLparam1(v_unit);                                                        \
    CAMLreturn(Val_long(__value));                                             \
  }

CAMLextern int caml_convert_signal_number(int);
CAMLextern int caml_rev_convert_signal_number(int);

DEF_CONST(lev_loop_break_cancel_code, EVBREAK_CANCEL)
DEF_CONST(lev_loop_break_one_code, EVBREAK_ONE)
DEF_CONST(lev_loop_break_all_code, EVBREAK_ALL)

DEF_CONST(lev_loop_run_once, EVRUN_ONCE);
DEF_CONST(lev_loop_run_nowait, EVRUN_NOWAIT);

DEF_BACKEND(poll, EVBACKEND_POLL)
DEF_BACKEND(select, EVBACKEND_SELECT)
DEF_BACKEND(epoll, EVBACKEND_EPOLL)
DEF_BACKEND(kqueue, EVBACKEND_KQUEUE)
DEF_BACKEND(devpoll, EVBACKEND_DEVPOLL)
DEF_BACKEND(port, EVBACKEND_PORT)
DEF_BACKEND(linuxaio, EVBACKEND_LINUXAIO)
DEF_BACKEND(iouring, EVBACKEND_IOURING)

DEF_LOOP_FLAG(auto, EVFLAG_AUTO)
DEF_LOOP_FLAG(noenv, EVFLAG_NOENV)
DEF_LOOP_FLAG(forkcheck, EVFLAG_FORKCHECK)
DEF_LOOP_FLAG(noinotify, EVFLAG_NOINOTIFY)
DEF_LOOP_FLAG(signalfd, EVFLAG_SIGNALFD)
DEF_LOOP_FLAG(nosigmask, EVFLAG_NOSIGMASK)
DEF_LOOP_FLAG(notimerfd, EVFLAG_NOTIMERFD)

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

#define DEF_STOP(__name)                                                       \
  CAMLprim value lev_##__name##_stop(value v_w, value v_ev) {                  \
    CAMLparam2(v_w, v_ev);                                                     \
    ev_##__name *w = Ev_val(ev_##__name, v_w);                                 \
    struct ev_loop *ev = Ev_loop_val(v_ev);                                    \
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

#define DEF_START(__name)                                                      \
  CAMLprim value lev_##__name##_start(value v_w, value v_ev) {                 \
    CAMLparam2(v_w, v_ev);                                                     \
    ev_##__name *w = Ev_val(ev_##__name, v_w);                                 \
    struct ev_loop *ev = Ev_loop_val(v_ev);                                    \
    ev_##__name##_start(ev, w);                                                \
    CAMLreturn(Val_unit);                                                      \
  }

DEF_START(cleanup)
DEF_START(io)
DEF_START(timer)
DEF_START(periodic)
DEF_START(signal)
DEF_START(stat)
DEF_START(embed)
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

static int compare_watchers(value a, value b) {
  uintptr_t left = (uintptr_t)Ev_watcher_val(a);
  uintptr_t right = (uintptr_t)Ev_watcher_val(b);
  return left < right ? -1 : left > right;
}

static intnat hash_watcher(value watcher) {
  return (intnat)(uintptr_t)Ev_watcher_val(watcher);
}

struct lev_watcher_meta {
  value data;
};

#define LEV_WATCHER_BOX(__name)                                                \
  struct lev_##__name {                                                        \
    ev_##__name ev;                                                            \
    struct lev_watcher_meta meta;                                              \
  };

LEV_WATCHER_BOX(timer);
LEV_WATCHER_BOX(cleanup);
LEV_WATCHER_BOX(async);
LEV_WATCHER_BOX(check);
LEV_WATCHER_BOX(prepare);
LEV_WATCHER_BOX(idle);
LEV_WATCHER_BOX(signal);
#if EV_CHILD_ENABLE
LEV_WATCHER_BOX(child);
#endif

struct periodic_cbs {
  value watcher;
  value reschedule;
};

struct lev_io_data {
  value callback;
  value fd;
};

struct lev_stat_data {
  value callback;
  char *path;
};

static struct custom_operations watcher_ops = {
    "lev.watcher",
    custom_finalize_default,
    compare_watchers,
    hash_watcher,
    custom_serialize_default,
    custom_deserialize_default,
    custom_compare_ext_default,
    custom_fixed_length_default};

static struct custom_operations embed_manual_ops = {
    "lev.embed",  custom_finalize_default,  compare_watchers,
    hash_watcher, custom_serialize_default, custom_deserialize_default};

static value lev_alloc_watcher_custom(void) {
  value v_w = caml_alloc_custom(&watcher_ops, sizeof(ev_watcher *), 0, 1);
  Ev_watcher_val(v_w) = NULL;
  return v_w;
}

static value lev_alloc_pair(value v0, value v1) {
  CAMLparam2(v0, v1);
  value v = caml_alloc_small(2, 0);
  Field(v, 0) = v0;
  Field(v, 1) = v1;
  CAMLreturn(v);
}

static void lev_attach_meta(ev_watcher *w, struct lev_watcher_meta *meta,
                            value v_data) {
  meta->data = v_data;
  w->data = meta;
  caml_register_generational_global_root(&meta->data);
}

static int compare_loops(value a, value b) {
  uintptr_t left = (uintptr_t)Ev_loop_val(a);
  uintptr_t right = (uintptr_t)Ev_loop_val(b);
  return left < right ? -1 : left > right;
}

static intnat hash_loop(value loop) {
  return (intnat)(uintptr_t)Ev_loop_val(loop);
}

static struct custom_operations loop_ops = {
    "lev.loop", custom_finalize_default,  compare_loops,
    hash_loop,  custom_serialize_default, custom_deserialize_default};

static value lev_alloc_loop(struct ev_loop *loop) {
  value v_loop = caml_alloc_custom(&loop_ops, sizeof(struct ev_loop *), 0, 1);
  Ev_loop_val(v_loop) = loop;
  return v_loop;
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

CAMLprim value lev_loop_backend(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = Ev_loop_val(v_loop);
  CAMLreturn(Val_int(ev_backend(loop)));
}

CAMLprim value lev_loop_depth(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = Ev_loop_val(v_loop);
  CAMLreturn(Val_int(ev_depth(loop)));
}

CAMLprim value lev_loop_now_update(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = Ev_loop_val(v_loop);
  ev_now_update(loop);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_loop_suspend(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = Ev_loop_val(v_loop);
  ev_suspend(loop);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_loop_ref(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = Ev_loop_val(v_loop);
  ev_ref(loop);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_loop_unref(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = Ev_loop_val(v_loop);
  ev_unref(loop);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_loop_resume(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = Ev_loop_val(v_loop);
  ev_resume(loop);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_loop_destroy(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = Ev_loop_val(v_loop);
  ev_loop_destroy(loop);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_loop_is_default(value v_loop) {
  CAMLparam1(v_loop);
  struct ev_loop *loop = Ev_loop_val(v_loop);
  CAMLreturn(Val_bool(ev_is_default_loop(loop)));
}

CAMLprim value lev_loop_break(value v_loop, value v_break) {
  CAMLparam2(v_loop, v_break);
  struct ev_loop *loop = Ev_loop_val(v_loop);
  ev_break(loop, Int_val(v_break));
  CAMLreturn(Val_unit);
}

CAMLprim value lev_ev_default(value v_flags) {
  CAMLparam1(v_flags);
  setup_syserr_cb();
  struct ev_loop *loop = ev_default_loop(Long_val(v_flags));
  if (!loop) {
    caml_failwith("unable to create loop");
  }
  CAMLreturn(lev_alloc_loop(loop));
}

CAMLprim value lev_ev_now(value v_ev) {
  CAMLparam1(v_ev);
  struct ev_loop *loop = Ev_loop_val(v_ev);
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
  CAMLparam1(v_flags);
  setup_syserr_cb();
  struct ev_loop *loop = ev_loop_new(Long_val(v_flags));
  if (!loop) {
    caml_failwith("unable to create loop");
  }
  CAMLreturn(lev_alloc_loop(loop));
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

CAMLprim value lev_ev_run(value v_ev, value v_run) {
  CAMLparam2(v_ev, v_run);
  struct ev_loop *loop = Ev_loop_val(v_ev);
  int run = Int_val(v_run);
  ev_set_loop_release_cb(loop, &release_lock, &acquire_lock);
  bool ret = ev_run(loop, run);
  CAMLreturn(Val_bool(ret));
}

static void lev_io_cb(EV_P_ ev_io *w, int revents) {
  struct lev_io_data *data = (struct lev_io_data *)w->data;
  caml_callback2(data->callback, data->fd,
                 Val_int(revents & (EV_READ | EV_WRITE)));
}

static void lev_watcher_cb(EV_P_ ev_watcher *w, int revents) {
  (void)EV_A;
  (void)revents;
  struct lev_watcher_meta *meta = (struct lev_watcher_meta *)w->data;
  value v_data = meta->data;
  caml_callback(Field(v_data, 0), Field(v_data, 1));
}

#define DEF_WATCHER_CB(__name)                                                 \
  static void lev_##__name##_cb(EV_P_ ev_##__name *w, int revents) {           \
    lev_watcher_cb(EV_A_(ev_watcher *) w, revents);                            \
  }

DEF_WATCHER_CB(timer)
DEF_WATCHER_CB(cleanup)
DEF_WATCHER_CB(async)
DEF_WATCHER_CB(check)
DEF_WATCHER_CB(prepare)
DEF_WATCHER_CB(idle)
DEF_WATCHER_CB(signal)

static void lev_periodic_cb(EV_P_ ev_periodic *w, int revents) {
  (void)EV_A;
  (void)revents;
  caml_callback((value)w->data, Val_unit);
}

static void lev_embed_cb(EV_P_ ev_embed *w, int revents) {
  (void)EV_A;
  (void)revents;
  caml_callback((value)w->data, Val_unit);
}

static ev_tstamp lev_periodic_reschedule_cb(ev_periodic *w, ev_tstamp now) {
  // TODO do we need this?
  CAMLparam0();
  CAMLlocal1(v_stamp);
  struct periodic_cbs *cbs = (struct periodic_cbs *)w->data;
  v_stamp = caml_callback(cbs->reschedule, lev_time_of_seconds(now));
  ev_tstamp result = lev_time_to_seconds(v_stamp);
  CAMLdrop;
  return result;
}

static void lev_periodic_watcher_cb(EV_P_ ev_periodic *w, int revents) {
  // TODO do we need this?
  struct periodic_cbs *cbs = (struct periodic_cbs *)w->data;
  caml_callback(cbs->watcher, Val_unit);
}

CAMLprim value lev_io_read_code(value v_unit) {
  CAMLparam1(v_unit);
  CAMLreturn(Val_int(EV_READ));
}

CAMLprim value lev_io_write_code(value v_unit) {
  CAMLparam1(v_unit);
  CAMLreturn(Val_int(EV_WRITE));
}

CAMLprim value lev_io_fd(value v_io) {
  CAMLparam1(v_io);
  ev_io *io = Ev_io_val(v_io);
  struct lev_io_data *data = (struct lev_io_data *)io->data;
  CAMLreturn(data->fd);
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
  CAMLlocal2(v_io, v_cb_applied);
  int flags = lev_io_flags_val(v_flags);
  ev_io *io = caml_stat_alloc(sizeof(ev_io));
  struct lev_io_data *data = caml_stat_alloc(sizeof(struct lev_io_data));
  ev_io_init(io, lev_io_cb, FD_val(v_raw_fd), flags);
  v_io = caml_alloc_custom(&watcher_ops, sizeof(struct ev_io *), 0, 1);
  Ev_io_val(v_io) = io;
  v_cb_applied = caml_callback(v_cb, v_io);
  data->callback = v_cb_applied;
  data->fd = v_fd;
  io->data = data;
  caml_register_generational_global_root(&data->callback);
  caml_register_generational_global_root(&data->fd);
  CAMLreturn(v_io);
}

CAMLprim value lev_io_modify(value v_io, value v_flags) {
  CAMLparam2(v_io, v_flags);
  ev_io *io = Ev_io_val(v_io);
  if (ev_is_active(io)) {
    caml_invalid_argument("Lev.Io.modify: watcher must be stopped");
  }
  int flags = lev_io_flags_val(v_flags);
  io->events = (io->events & EV__IOFDSET) | flags;
  CAMLreturn(Val_unit);
}

CAMLprim value lev_io_destroy(value v_io) {
  CAMLparam1(v_io);
  ev_io *io = Ev_io_val(v_io);
  struct lev_io_data *data = (struct lev_io_data *)io->data;
  caml_remove_generational_global_root(&data->callback);
  caml_remove_generational_global_root(&data->fd);
  caml_stat_free(data);
  caml_stat_free(io);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_timer_create(value v_cb, value v_after, value v_repeat) {
  CAMLparam3(v_cb, v_after, v_repeat);
  CAMLlocal2(v_timer, v_data);
  ev_tstamp after = lev_span_to_seconds(v_after);
  ev_tstamp repeat = lev_span_to_seconds(v_repeat);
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
  ev_timer *timer = Ev_timer_val(v_timer);
  struct ev_loop *ev = Ev_loop_val(v_ev);
  CAMLreturn(lev_span_of_seconds(ev_timer_remaining(ev, timer)));
}

CAMLprim value lev_timer_again(value v_timer, value v_ev) {
  CAMLparam2(v_timer, v_ev);
  ev_timer *timer = Ev_timer_val(v_timer);
  struct ev_loop *ev = Ev_loop_val(v_ev);
  ev_timer_again(ev, timer);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_periodic_create_regular(value v_cb, value v_offset,
                                           value v_interval) {
  CAMLparam3(v_cb, v_offset, v_interval);
  CAMLlocal2(v_periodic, v_cb_applied);
  ev_periodic *periodic = caml_stat_alloc(sizeof(ev_periodic));
  ev_periodic_init(periodic, lev_periodic_cb, lev_time_to_seconds(v_offset),
                   lev_span_to_seconds(v_interval), NULL);
  v_periodic =
      caml_alloc_custom(&watcher_ops, sizeof(struct ev_periodic *), 0, 1);
  Ev_periodic_val(v_periodic) = periodic;
  v_cb_applied = caml_callback(v_cb, v_periodic);
  periodic->data = (void *)v_cb_applied;
  caml_register_generational_global_root((value *)(&(periodic->data)));
  CAMLreturn(v_periodic);
}

CAMLprim value lev_periodic_create_custom(value v_cb, value v_reschedule) {
  CAMLparam2(v_cb, v_reschedule);
  CAMLlocal3(v_periodic, v_cb_applied, v_reschedule_applied);
  ev_periodic *periodic = caml_stat_alloc(sizeof(ev_periodic));
  ev_periodic_init(periodic, lev_periodic_watcher_cb, 0, 0,
                   lev_periodic_reschedule_cb);
  v_periodic =
      caml_alloc_custom(&watcher_ops, sizeof(struct ev_periodic *), 0, 1);
  Ev_periodic_val(v_periodic) = periodic;
  struct periodic_cbs *cbs = caml_stat_alloc(sizeof(struct periodic_cbs));
  v_cb_applied = caml_callback(v_cb, v_periodic);
  v_reschedule_applied = caml_callback(v_reschedule, v_periodic);
  cbs->watcher = v_cb_applied;
  cbs->reschedule = v_reschedule_applied;
  periodic->data = (void *)cbs;
  caml_register_generational_global_root((value *)(&(cbs->watcher)));
  caml_register_generational_global_root((value *)(&(cbs->reschedule)));
  CAMLreturn(v_periodic);
}

CAMLprim value lev_periodic_destroy(value v_w) {
  CAMLparam1(v_w);
  ev_periodic *w = Ev_periodic_val(v_w);
  if (w->reschedule_cb == NULL) {
    caml_remove_generational_global_root((value *)(&(w->data)));
  } else {
    struct periodic_cbs *cbs = (struct periodic_cbs *)w->data;
    caml_remove_generational_global_root(&(cbs->watcher));
    caml_remove_generational_global_root(&(cbs->reschedule));
    caml_stat_free(cbs);
  }
  caml_stat_free(w);
  CAMLreturn(Val_unit);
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
  caml_callback3(Field(v_data, 0), Field(v_data, 1), Val_int(w->rpid),
                 v_status);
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

CAMLprim value lev_embed_sweep(value v_embed, value v_loop) {
  CAMLparam2(v_loop, v_embed);
  struct ev_loop *loop = Ev_loop_val(v_loop);
  ev_embed *embed = Ev_val(ev_embed, v_embed);
  ev_embed_sweep(loop, embed);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_feed_signal(value v_signal) {
  CAMLparam1(v_signal);
  int signal = caml_convert_signal_number(Int_val(v_signal));
  ev_feed_signal(signal);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_loop_feed_signal_event(value v_loop, value v_signal) {
  CAMLparam2(v_loop, v_signal);
  int signal = caml_convert_signal_number(Int_val(v_signal));
  struct ev_loop *loop = Ev_loop_val(v_loop);
  ev_feed_signal_event(loop, signal);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_signal_create(value v_cb, value v_signal) {
  CAMLparam2(v_cb, v_signal);
  CAMLlocal2(v_w, v_data);
  int signal = caml_convert_signal_number(Int_val(v_signal));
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
  struct ev_loop *loop = Ev_loop_val(v_loop);
  ev_async *async = Ev_val(ev_async, v_async);
  ev_async_send(loop, async);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_async_pending(value v_async) {
  CAMLparam1(v_async);
  ev_async *async = Ev_val(ev_async, v_async);
  CAMLreturn(Val_bool(ev_async_pending(async)));
}

CAMLprim value lev_embed_create_automatic(value v_loop) {
  CAMLparam1(v_loop);
  CAMLlocal1(v_w);
  struct ev_loop *loop = Ev_loop_val(v_loop);
  ev_embed *w = caml_stat_alloc(sizeof(ev_embed));
  ev_embed_init(w, NULL, loop);
  v_w = caml_alloc_custom(&embed_manual_ops, sizeof(struct ev_embed *), 0, 1);
  Ev_val(ev_embed, v_w) = w;
  CAMLreturn(v_w);
}

CAMLprim value lev_embed_create_manual(value v_cb, value v_loop) {
  CAMLparam2(v_cb, v_loop);
  CAMLlocal2(v_w, v_cb_applied);
  struct ev_loop *loop = Ev_loop_val(v_loop);
  ev_embed *w = caml_stat_alloc(sizeof(ev_embed));
  ev_embed_init(w, lev_embed_cb, loop);
  v_w = caml_alloc_custom(&watcher_ops, sizeof(struct ev_embed *), 0, 1);
  Ev_val(ev_embed, v_w) = w;
  v_cb_applied = caml_callback(v_cb, v_w);
  w->data = (void *)v_cb_applied;
  caml_register_generational_global_root((value *)(&(w->data)));
  CAMLreturn(v_w);
}

CAMLprim value lev_watcher_is_active(value v_w) {
  CAMLparam1(v_w);
  CAMLlocal1(v_active);
  ev_watcher *w = Ev_val(ev_watcher, v_w);
  v_active = Val_bool(ev_is_active(w));
  CAMLreturn(v_active);
}

CAMLprim value lev_watcher_is_pending(value v_w) {
  CAMLparam1(v_w);
  CAMLlocal1(v_pending);
  ev_watcher *w = Ev_val(ev_watcher, v_w);
  v_pending = Val_bool(ev_is_pending(w));
  CAMLreturn(v_pending);
}

CAMLprim value lev_watcher_destroy(value v_w) {
  CAMLparam1(v_w);
  ev_watcher *w = Ev_val(ev_watcher, v_w);
  struct lev_watcher_meta *meta = (struct lev_watcher_meta *)w->data;
  caml_remove_generational_global_root(&meta->data);
  caml_stat_free(w);
  CAMLreturn(Val_unit);
}

CAMLprim value lev_embed_destroy(value v_embed) {
  CAMLparam1(v_embed);
  ev_embed *w = Ev_val(ev_embed, v_embed);
  if (Custom_ops_val(v_embed) == &watcher_ops) {
    caml_remove_generational_global_root((value *)(&(w->data)));
  }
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

static void lev_stat_cb(EV_P_ ev_stat *w, int revents) {
  struct lev_stat_data *data = (struct lev_stat_data *)w->data;
  caml_callback(data->callback, Val_unit);
}

CAMLprim value lev_stat_create(value v_cb, value v_path, value v_interval) {
  CAMLparam3(v_cb, v_path, v_interval);
  CAMLlocal2(v_w, v_cb_applied);
  ev_stat *w = caml_stat_alloc(sizeof(ev_stat));
  struct lev_stat_data *data = caml_stat_alloc(sizeof(struct lev_stat_data));
  const char *path = caml_stat_strdup(String_val(v_path));
  ev_stat_init(w, lev_stat_cb, path, lev_span_to_seconds(v_interval));
  v_w = caml_alloc_custom(&watcher_ops, sizeof(struct ev_stat *), 0, 1);
  Ev_val(ev_stat, v_w) = w;
  v_cb_applied = caml_callback(v_cb, v_w);
  data->callback = v_cb_applied;
  data->path = (char *)path;
  w->data = data;
  caml_register_generational_global_root(&data->callback);
  CAMLreturn(v_w);
}

// below is taken from OCaml's stat implementation

/* Transform a (seconds, nanoseconds) time stamp (in the style of
   struct timespec) to a number of seconds in floating-point.
   Make sure the integer part of the result is always equal to [seconds]
   (issue #9490). */

static double stat_timestamp(time_t sec, long nsec) {
  /* The conversion of sec to FP is exact for the foreseeable future.
     (It starts rounding when sec > 2^53, i.e. in 285 million years.) */
  double s = (double)sec;
  /* The conversion of nsec to fraction of seconds can round.
     Still, we have 0 <= n < 1.0. */
  double n = (double)nsec / 1e9;
  /* The sum s + n can round up, hence s <= t + <= s + 1.0 */
  double t = s + n;
  /* Detect the "round up to s + 1" case and decrease t so that
     its integer part is s. */
  if (t == s + 1.0)
    t = nextafter(t, s);
  return t;
}

static int file_kind_table[] = {S_IFREG, S_IFDIR, S_IFCHR, S_IFBLK,
                                S_IFLNK, S_IFIFO, S_IFSOCK};

static value cst_to_constr(int n, int *tbl, int size, int deflt) {
  int i;
  for (i = 0; i < size; i++)
    if (n == tbl[i])
      return Val_int(i);
  return Val_int(deflt);
}

// TODO eventually use the same configure script as in ocaml's unix
#define NSEC(buf, field) 0
#define Val_file_offset(fofs) caml_copy_int64(fofs)

CAMLprim value lev_stat_stat(value v_w) {
  CAMLparam1(v_w);
  CAMLlocal5(v_atime, v_mtime, v_ctime, v_offset, v);
  ev_stat *watcher_stat = Ev_val(ev_stat, v_w);
  ev_statdata *stat = &watcher_stat->attr;

  v_atime = caml_copy_double(stat_timestamp(stat->st_atime, NSEC(buf, a)));
  v_mtime = caml_copy_double(stat_timestamp(stat->st_mtime, NSEC(buf, m)));
  v_ctime = caml_copy_double(stat_timestamp(stat->st_ctime, NSEC(buf, c)));

  bool use_64 = false;
  v_offset = use_64 ? Val_file_offset(stat->st_size) : Val_int(stat->st_size);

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
  Field(v, 8) = v_offset;
  Field(v, 9) = v_atime;
  Field(v, 10) = v_mtime;
  Field(v, 11) = v_ctime;
  CAMLreturn(v);
}

#endif

CAMLprim value lev_stat_destroy(value v_w) {
  CAMLparam1(v_w);
  ev_stat *w = Ev_val(ev_stat, v_w);
  struct lev_stat_data *data = (struct lev_stat_data *)w->data;
  caml_remove_generational_global_root(&data->callback);
  caml_stat_free(data->path);
  caml_stat_free(data);
  caml_stat_free(w);
  CAMLreturn(Val_unit);
}
