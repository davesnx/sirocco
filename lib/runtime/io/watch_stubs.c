/* File watcher stubs - inotify (Linux) / kqueue (macOS) */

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
#include <sys/inotify.h>
#define USE_INOTIFY 1
#elif defined(__APPLE__) || defined(__FreeBSD__)
#include <sys/event.h>
#include <sys/time.h>
#define USE_KQUEUE 1
#else
#error "Unsupported platform for file watching"
#endif

/* Event buffer size */
#define EVENT_BUF_LEN (1024 * (sizeof(struct inotify_event) + 256))

/*
 * Watcher structure stored as a custom block
 */
typedef struct {
#ifdef USE_INOTIFY
    int inotify_fd;     /* inotify instance fd */
    int watch_fd;       /* watch descriptor */
#else
    int kqueue_fd;      /* kqueue instance */
    int file_fd;        /* fd of watched file/dir */
#endif
    char *path;         /* watched path (strdup'd) */
} watcher_t;

static void finalize_watcher(value v) {
    watcher_t *w = (watcher_t *)Data_custom_val(v);
#ifdef USE_INOTIFY
    if (w->watch_fd >= 0 && w->inotify_fd >= 0) {
        inotify_rm_watch(w->inotify_fd, w->watch_fd);
    }
    if (w->inotify_fd >= 0) {
        close(w->inotify_fd);
    }
#else
    if (w->file_fd >= 0) {
        close(w->file_fd);
    }
    if (w->kqueue_fd >= 0) {
        close(w->kqueue_fd);
    }
#endif
    if (w->path) {
        free(w->path);
    }
}

static struct custom_operations watcher_ops = {
    "sirocco.file_watcher",
    finalize_watcher,
    custom_compare_default,
    custom_hash_default,
    custom_serialize_default,
    custom_deserialize_default,
    custom_compare_ext_default,
    custom_fixed_length_default
};

/* Create a file watcher */
CAMLprim value caml_watch_create(value v_path) {
    CAMLparam1(v_path);
    CAMLlocal1(v);

    const char *path = String_val(v_path);

    v = caml_alloc_custom(&watcher_ops, sizeof(watcher_t), 0, 1);
    watcher_t *w = (watcher_t *)Data_custom_val(v);

    w->path = strdup(path);
    if (!w->path) {
        caml_failwith("strdup failed");
    }

#ifdef USE_INOTIFY
    w->inotify_fd = inotify_init1(IN_NONBLOCK | IN_CLOEXEC);
    if (w->inotify_fd < 0) {
        free(w->path);
        caml_failwith("inotify_init1 failed");
    }

    /* Watch for modifications, creates, deletes, moves */
    w->watch_fd = inotify_add_watch(w->inotify_fd, path,
        IN_MODIFY | IN_CREATE | IN_DELETE | IN_MOVED_FROM | IN_MOVED_TO |
        IN_DELETE_SELF | IN_MOVE_SELF | IN_ATTRIB);

    if (w->watch_fd < 0) {
        close(w->inotify_fd);
        free(w->path);
        caml_failwith("inotify_add_watch failed");
    }
#else /* USE_KQUEUE */
    w->kqueue_fd = kqueue();
    if (w->kqueue_fd < 0) {
        free(w->path);
        caml_failwith("kqueue failed");
    }

    /* Open the file/dir to watch */
    w->file_fd = open(path, O_RDONLY | O_EVTONLY);
    if (w->file_fd < 0) {
        close(w->kqueue_fd);
        free(w->path);
        caml_failwith("open failed for watch");
    }

    /* Register for various events */
    struct kevent kev;
    EV_SET(&kev, w->file_fd, EVFILT_VNODE,
           EV_ADD | EV_ENABLE | EV_CLEAR,
           NOTE_WRITE | NOTE_DELETE | NOTE_EXTEND | NOTE_ATTRIB |
           NOTE_RENAME | NOTE_REVOKE,
           0, NULL);

    if (kevent(w->kqueue_fd, &kev, 1, NULL, 0, NULL) < 0) {
        close(w->file_fd);
        close(w->kqueue_fd);
        free(w->path);
        caml_failwith("kevent register failed");
    }
#endif

    CAMLreturn(v);
}

/* Get the fd to poll for events */
CAMLprim value caml_watch_fd(value v_watcher) {
    CAMLparam1(v_watcher);
    watcher_t *w = (watcher_t *)Data_custom_val(v_watcher);

#ifdef USE_INOTIFY
    CAMLreturn(Val_int(w->inotify_fd));
#else
    CAMLreturn(Val_int(w->kqueue_fd));
#endif
}

/* Read pending events - returns array of (event_type, filename option) */
CAMLprim value caml_watch_read_events(value v_watcher) {
    CAMLparam1(v_watcher);
    CAMLlocal3(v_list, v_event, v_filename);

    watcher_t *w = (watcher_t *)Data_custom_val(v_watcher);
    v_list = Val_emptylist;

#ifdef USE_INOTIFY
    char buf[EVENT_BUF_LEN];
    ssize_t len = read(w->inotify_fd, buf, sizeof(buf));

    if (len <= 0) {
        CAMLreturn(v_list);
    }

    /* Process events in reverse order to build list */
    char *ptr = buf;
    while (ptr < buf + len) {
        struct inotify_event *event = (struct inotify_event *)ptr;

        /* Determine event type */
        const char *event_type = "change";
        if (event->mask & (IN_CREATE | IN_MOVED_TO)) {
            event_type = "rename";
        } else if (event->mask & (IN_DELETE | IN_MOVED_FROM | IN_DELETE_SELF | IN_MOVE_SELF)) {
            event_type = "rename";
        }

        /* Create event tuple: (event_type, filename_option) */
        v_event = caml_alloc_tuple(2);
        Store_field(v_event, 0, caml_copy_string(event_type));

        if (event->len > 0) {
            v_filename = caml_alloc(1, 0); /* Some */
            Store_field(v_filename, 0, caml_copy_string(event->name));
        } else {
            v_filename = Val_int(0); /* None */
        }
        Store_field(v_event, 1, v_filename);

        /* Prepend to list */
        CAMLlocal1(v_cons);
        v_cons = caml_alloc(2, 0);
        Store_field(v_cons, 0, v_event);
        Store_field(v_cons, 1, v_list);
        v_list = v_cons;

        ptr += sizeof(struct inotify_event) + event->len;
    }
#else /* USE_KQUEUE */
    struct kevent events[16];
    struct timespec ts = {0, 0}; /* Non-blocking */

    int nready = kevent(w->kqueue_fd, NULL, 0, events, 16, &ts);

    for (int i = nready - 1; i >= 0; i--) {
        struct kevent *ev = &events[i];

        const char *event_type = "change";
        if (ev->fflags & (NOTE_DELETE | NOTE_RENAME | NOTE_REVOKE)) {
            event_type = "rename";
        }

        v_event = caml_alloc_tuple(2);
        Store_field(v_event, 0, caml_copy_string(event_type));
        Store_field(v_event, 1, Val_int(0)); /* None - kqueue doesn't give filename */

        CAMLlocal1(v_cons);
        v_cons = caml_alloc(2, 0);
        Store_field(v_cons, 0, v_event);
        Store_field(v_cons, 1, v_list);
        v_list = v_cons;
    }
#endif

    CAMLreturn(v_list);
}

/* Close the watcher */
CAMLprim value caml_watch_close(value v_watcher) {
    CAMLparam1(v_watcher);
    watcher_t *w = (watcher_t *)Data_custom_val(v_watcher);

#ifdef USE_INOTIFY
    if (w->watch_fd >= 0 && w->inotify_fd >= 0) {
        inotify_rm_watch(w->inotify_fd, w->watch_fd);
        w->watch_fd = -1;
    }
    if (w->inotify_fd >= 0) {
        close(w->inotify_fd);
        w->inotify_fd = -1;
    }
#else
    if (w->file_fd >= 0) {
        close(w->file_fd);
        w->file_fd = -1;
    }
    if (w->kqueue_fd >= 0) {
        close(w->kqueue_fd);
        w->kqueue_fd = -1;
    }
#endif

    CAMLreturn(Val_unit);
}


