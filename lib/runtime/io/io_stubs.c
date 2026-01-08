#define CAML_NAME_SPACE
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/custom.h>

#include <unistd.h>
#include <fcntl.h>
#include <errno.h>
#include <string.h>

#ifdef __linux__
#include <sys/epoll.h>
#include <sys/eventfd.h>
#define USE_EPOLL 1
#elif defined(__APPLE__) || defined(__FreeBSD__)
#include <sys/event.h>
#include <sys/time.h>
#define USE_KQUEUE 1
#else
#error "Unsupported platform - need epoll (Linux) or kqueue (macOS/BSD)"
#endif

/* Maximum events to return from a single poll */
#define MAX_EVENTS 256

/* Event types matching OCaml variant */
#define EVENT_READ 0
#define EVENT_WRITE 1
#define EVENT_READWRITE 2

/*
 * Backend structure stored as a custom block
 */
typedef struct {
    int poll_fd;      /* epoll fd or kqueue fd */
    int wakeup_fd;    /* eventfd (Linux) or pipe write end (macOS) */
    int wakeup_read;  /* pipe read end (macOS only, -1 on Linux) */
#ifdef USE_EPOLL
    struct epoll_event events[MAX_EVENTS];
#else
    struct kevent events[MAX_EVENTS];
#endif
} io_backend_t;

static void finalize_backend(value v) {
    io_backend_t *backend = (io_backend_t *)Data_custom_val(v);
    if (backend->poll_fd >= 0) {
        close(backend->poll_fd);
    }
    if (backend->wakeup_fd >= 0) {
        close(backend->wakeup_fd);
    }
    if (backend->wakeup_read >= 0) {
        close(backend->wakeup_read);
    }
}

static struct custom_operations backend_ops = {
    "sirocco.io_backend",
    finalize_backend,
    custom_compare_default,
    custom_hash_default,
    custom_serialize_default,
    custom_deserialize_default,
    custom_compare_ext_default,
    custom_fixed_length_default
};

/* Create a new I/O backend */
CAMLprim value caml_io_backend_create(value unit) {
    CAMLparam1(unit);
    CAMLlocal1(v);

    v = caml_alloc_custom(&backend_ops, sizeof(io_backend_t), 0, 1);
    io_backend_t *backend = (io_backend_t *)Data_custom_val(v);

    backend->poll_fd = -1;
    backend->wakeup_fd = -1;
    backend->wakeup_read = -1;

#ifdef USE_EPOLL
    backend->poll_fd = epoll_create1(EPOLL_CLOEXEC);
    if (backend->poll_fd < 0) {
        caml_failwith("epoll_create1 failed");
    }

    backend->wakeup_fd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    if (backend->wakeup_fd < 0) {
        close(backend->poll_fd);
        caml_failwith("eventfd failed");
    }

    /* Register wakeup fd for reading */
    struct epoll_event ev;
    ev.events = EPOLLIN;
    ev.data.fd = backend->wakeup_fd;
    if (epoll_ctl(backend->poll_fd, EPOLL_CTL_ADD, backend->wakeup_fd, &ev) < 0) {
        close(backend->wakeup_fd);
        close(backend->poll_fd);
        caml_failwith("epoll_ctl failed for wakeup fd");
    }
#else /* USE_KQUEUE */
    backend->poll_fd = kqueue();
    if (backend->poll_fd < 0) {
        caml_failwith("kqueue failed");
    }

    /* Use a pipe for wakeup on macOS */
    int pipefd[2];
    if (pipe(pipefd) < 0) {
        close(backend->poll_fd);
        caml_failwith("pipe failed");
    }

    /* Make non-blocking */
    fcntl(pipefd[0], F_SETFL, O_NONBLOCK);
    fcntl(pipefd[1], F_SETFL, O_NONBLOCK);
    fcntl(pipefd[0], F_SETFD, FD_CLOEXEC);
    fcntl(pipefd[1], F_SETFD, FD_CLOEXEC);

    backend->wakeup_read = pipefd[0];
    backend->wakeup_fd = pipefd[1];

    /* Register wakeup pipe for reading */
    struct kevent kev;
    EV_SET(&kev, backend->wakeup_read, EVFILT_READ, EV_ADD | EV_CLEAR, 0, 0, NULL);
    if (kevent(backend->poll_fd, &kev, 1, NULL, 0, NULL) < 0) {
        close(backend->wakeup_read);
        close(backend->wakeup_fd);
        close(backend->poll_fd);
        caml_failwith("kevent failed for wakeup pipe");
    }
#endif

    CAMLreturn(v);
}

/* Add a file descriptor */
CAMLprim value caml_io_backend_add(value v_backend, value v_fd, value v_type) {
    CAMLparam3(v_backend, v_fd, v_type);

    io_backend_t *backend = (io_backend_t *)Data_custom_val(v_backend);
    int fd = Int_val(v_fd);
    int type = Int_val(v_type);

#ifdef USE_EPOLL
    struct epoll_event ev;
    ev.data.fd = fd;
    ev.events = 0;
    if (type == EVENT_READ || type == EVENT_READWRITE) {
        ev.events |= EPOLLIN;
    }
    if (type == EVENT_WRITE || type == EVENT_READWRITE) {
        ev.events |= EPOLLOUT;
    }

    if (epoll_ctl(backend->poll_fd, EPOLL_CTL_ADD, fd, &ev) < 0) {
        caml_failwith("epoll_ctl ADD failed");
    }
#else
    struct kevent kev[2];
    int nchanges = 0;

    if (type == EVENT_READ || type == EVENT_READWRITE) {
        EV_SET(&kev[nchanges], fd, EVFILT_READ, EV_ADD | EV_CLEAR, 0, 0, NULL);
        nchanges++;
    }
    if (type == EVENT_WRITE || type == EVENT_READWRITE) {
        EV_SET(&kev[nchanges], fd, EVFILT_WRITE, EV_ADD | EV_CLEAR, 0, 0, NULL);
        nchanges++;
    }

    if (kevent(backend->poll_fd, kev, nchanges, NULL, 0, NULL) < 0) {
        caml_failwith("kevent ADD failed");
    }
#endif

    CAMLreturn(Val_unit);
}

/* Modify a file descriptor */
CAMLprim value caml_io_backend_modify(value v_backend, value v_fd, value v_type) {
    CAMLparam3(v_backend, v_fd, v_type);

    io_backend_t *backend = (io_backend_t *)Data_custom_val(v_backend);
    int fd = Int_val(v_fd);
    int type = Int_val(v_type);

#ifdef USE_EPOLL
    struct epoll_event ev;
    ev.data.fd = fd;
    ev.events = 0;
    if (type == EVENT_READ || type == EVENT_READWRITE) {
        ev.events |= EPOLLIN;
    }
    if (type == EVENT_WRITE || type == EVENT_READWRITE) {
        ev.events |= EPOLLOUT;
    }

    if (epoll_ctl(backend->poll_fd, EPOLL_CTL_MOD, fd, &ev) < 0) {
        caml_failwith("epoll_ctl MOD failed");
    }
#else
    /* kqueue: remove old filters and add new ones */
    struct kevent kev[4];
    int nchanges = 0;

    /* Remove both filters first */
    EV_SET(&kev[nchanges], fd, EVFILT_READ, EV_DELETE, 0, 0, NULL);
    nchanges++;
    EV_SET(&kev[nchanges], fd, EVFILT_WRITE, EV_DELETE, 0, 0, NULL);
    nchanges++;

    /* Add back the ones we want */
    if (type == EVENT_READ || type == EVENT_READWRITE) {
        EV_SET(&kev[nchanges], fd, EVFILT_READ, EV_ADD | EV_CLEAR, 0, 0, NULL);
        nchanges++;
    }
    if (type == EVENT_WRITE || type == EVENT_READWRITE) {
        EV_SET(&kev[nchanges], fd, EVFILT_WRITE, EV_ADD | EV_CLEAR, 0, 0, NULL);
        nchanges++;
    }

    /* Ignore errors from DELETE (fd might not have that filter) */
    kevent(backend->poll_fd, kev, nchanges, NULL, 0, NULL);
#endif

    CAMLreturn(Val_unit);
}

/* Remove a file descriptor */
CAMLprim value caml_io_backend_remove(value v_backend, value v_fd) {
    CAMLparam2(v_backend, v_fd);

    io_backend_t *backend = (io_backend_t *)Data_custom_val(v_backend);
    int fd = Int_val(v_fd);

#ifdef USE_EPOLL
    /* epoll_ctl with NULL event for delete (Linux 2.6.9+) */
    epoll_ctl(backend->poll_fd, EPOLL_CTL_DEL, fd, NULL);
#else
    struct kevent kev[2];
    EV_SET(&kev[0], fd, EVFILT_READ, EV_DELETE, 0, 0, NULL);
    EV_SET(&kev[1], fd, EVFILT_WRITE, EV_DELETE, 0, 0, NULL);
    kevent(backend->poll_fd, kev, 2, NULL, 0, NULL);
#endif

    CAMLreturn(Val_unit);
}

/* Poll for events */
CAMLprim value caml_io_backend_poll(value v_backend, value v_timeout) {
    CAMLparam2(v_backend, v_timeout);
    CAMLlocal2(v_array, v_event);

    io_backend_t *backend = (io_backend_t *)Data_custom_val(v_backend);
    int timeout_ms = Int_val(v_timeout);
    int nready;

#ifdef USE_EPOLL
    caml_enter_blocking_section();
    nready = epoll_wait(backend->poll_fd, backend->events, MAX_EVENTS, timeout_ms);
    caml_leave_blocking_section();

    if (nready < 0) {
        if (errno == EINTR) {
            nready = 0;
        } else {
            caml_failwith("epoll_wait failed");
        }
    }

    /* Count actual events (excluding wakeup) */
    int count = 0;
    for (int i = 0; i < nready; i++) {
        if (backend->events[i].data.fd != backend->wakeup_fd) {
            count++;
        }
    }

    v_array = caml_alloc(count, 0);
    int idx = 0;

    for (int i = 0; i < nready; i++) {
        struct epoll_event *ev = &backend->events[i];

        /* Skip wakeup fd */
        if (ev->data.fd == backend->wakeup_fd) {
            /* Consume the wakeup */
            uint64_t val;
            read(backend->wakeup_fd, &val, sizeof(val));
            continue;
        }

        v_event = caml_alloc(4, 0);
        Store_field(v_event, 0, Val_int(ev->data.fd));
        Store_field(v_event, 1, Val_bool(ev->events & EPOLLIN));
        Store_field(v_event, 2, Val_bool(ev->events & EPOLLOUT));
        Store_field(v_event, 3, Val_bool(ev->events & (EPOLLERR | EPOLLHUP)));
        Store_field(v_array, idx, v_event);
        idx++;
    }
#else /* USE_KQUEUE */
    struct timespec ts;
    struct timespec *pts = NULL;

    if (timeout_ms >= 0) {
        ts.tv_sec = timeout_ms / 1000;
        ts.tv_nsec = (timeout_ms % 1000) * 1000000L;
        pts = &ts;
    }

    caml_enter_blocking_section();
    nready = kevent(backend->poll_fd, NULL, 0, backend->events, MAX_EVENTS, pts);
    caml_leave_blocking_section();

    if (nready < 0) {
        if (errno == EINTR) {
            nready = 0;
        } else {
            caml_failwith("kevent poll failed");
        }
    }

    /* Count actual events (excluding wakeup) */
    int count = 0;
    for (int i = 0; i < nready; i++) {
        if ((int)backend->events[i].ident != backend->wakeup_read) {
            count++;
        }
    }

    v_array = caml_alloc(count, 0);
    int idx = 0;

    for (int i = 0; i < nready; i++) {
        struct kevent *ev = &backend->events[i];

        /* Skip wakeup pipe */
        if ((int)ev->ident == backend->wakeup_read) {
            /* Consume the wakeup */
            char buf[64];
            while (read(backend->wakeup_read, buf, sizeof(buf)) > 0) {}
            continue;
        }

        v_event = caml_alloc(4, 0);
        Store_field(v_event, 0, Val_int((int)ev->ident));
        Store_field(v_event, 1, Val_bool(ev->filter == EVFILT_READ));
        Store_field(v_event, 2, Val_bool(ev->filter == EVFILT_WRITE));
        Store_field(v_event, 3, Val_bool(ev->flags & EV_ERROR));
        Store_field(v_array, idx, v_event);
        idx++;
    }
#endif

    CAMLreturn(v_array);
}

/* Close the backend */
CAMLprim value caml_io_backend_close(value v_backend) {
    CAMLparam1(v_backend);

    io_backend_t *backend = (io_backend_t *)Data_custom_val(v_backend);

    if (backend->poll_fd >= 0) {
        close(backend->poll_fd);
        backend->poll_fd = -1;
    }
    if (backend->wakeup_fd >= 0) {
        close(backend->wakeup_fd);
        backend->wakeup_fd = -1;
    }
    if (backend->wakeup_read >= 0) {
        close(backend->wakeup_read);
        backend->wakeup_read = -1;
    }

    CAMLreturn(Val_unit);
}

/* Get wakeup fd */
CAMLprim value caml_io_backend_wakeup_fd(value v_backend) {
    CAMLparam1(v_backend);
    io_backend_t *backend = (io_backend_t *)Data_custom_val(v_backend);
    CAMLreturn(Val_int(backend->wakeup_fd));
}

/* Wakeup a blocking poll */
CAMLprim value caml_io_backend_wakeup(value v_backend) {
    CAMLparam1(v_backend);
    io_backend_t *backend = (io_backend_t *)Data_custom_val(v_backend);

#ifdef USE_EPOLL
    uint64_t val = 1;
    write(backend->wakeup_fd, &val, sizeof(val));
#else
    char c = 1;
    write(backend->wakeup_fd, &c, 1);
#endif

    CAMLreturn(Val_unit);
}

/* Consume wakeup signal */
CAMLprim value caml_io_backend_consume_wakeup(value v_backend) {
    CAMLparam1(v_backend);
    io_backend_t *backend = (io_backend_t *)Data_custom_val(v_backend);

#ifdef USE_EPOLL
    uint64_t val;
    read(backend->wakeup_fd, &val, sizeof(val));
#else
    char buf[64];
    while (read(backend->wakeup_read, buf, sizeof(buf)) > 0) {}
#endif

    CAMLreturn(Val_unit);
}

