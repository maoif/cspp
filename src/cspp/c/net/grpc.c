#include "../build-config.h"
#include "../common/common.h"
#include "../common/optional_library.h"

#include <pthread.h>
#include <errno.h>
#include <fcntl.h>
#include <string.h>
#ifdef __linux__
#include <sys/eventfd.h>
#endif

#if CSPP_WITH_GRPC
#include <grpc/grpc.h>
#include <grpc/byte_buffer.h>
#include <grpc/byte_buffer_reader.h>
#include <grpc/credentials.h>
#include <grpc/slice.h>
#include <grpc/support/alloc.h>
#include <grpc/support/time.h>
#endif

typedef struct cspp_grpc_server cspp_grpc_server;
typedef struct cspp_grpc_server_call cspp_grpc_server_call;
typedef struct cspp_grpc_unary_call cspp_grpc_unary_call;
typedef struct cspp_grpc_stream cspp_grpc_stream;
typedef struct cspp_grpc_completed_tag cspp_grpc_completed_tag;
typedef struct cspp_grpc_retired_tag cspp_grpc_retired_tag;

#define CSPP_GRPC_STREAM_SHAPE_SERVER 1
#define CSPP_GRPC_STREAM_SHAPE_CLIENT 2
#define CSPP_GRPC_STREAM_SHAPE_BIDI 3

#define CSPP_GRPC_STREAM_SIDE_CLIENT 1
#define CSPP_GRPC_STREAM_SIDE_SERVER 2

struct cspp_grpc_server {
  grpc_server *server;
  grpc_completion_queue *cq;
  int shutdown_started;
  int port;
};

struct cspp_grpc_server_call {
  cspp_grpc_server *server;
  grpc_call *call;
  grpc_call_details details;
  grpc_metadata_array request_metadata;
  grpc_byte_buffer *request_payload;
  int cancelled;
};

struct cspp_grpc_unary_call {
  grpc_completion_queue *cq;
  int owns_cq;
  grpc_call *call;
  grpc_metadata *send_metadata;
  size_t send_metadata_count;
  grpc_metadata_array recv_initial_metadata;
  grpc_metadata_array recv_trailing_metadata;
  grpc_byte_buffer *send_message;
  grpc_byte_buffer *recv_message;
  grpc_status_code status;
  grpc_slice status_details;
  const char *error_string;
};

struct cspp_grpc_completed_tag {
  void *tag;
  int success;
  cspp_grpc_completed_tag *next;
};

struct cspp_grpc_retired_tag {
  void *tag;
  void *owner;
  void (*cleanup)(void *);
  cspp_grpc_retired_tag *next;
};

struct cspp_grpc_stream {
  grpc_completion_queue *cq;
  grpc_call *call;
  cspp_grpc_server *server;
  grpc_metadata *send_metadata;
  size_t send_metadata_count;
  grpc_metadata_array recv_initial_metadata;
  grpc_metadata_array recv_trailing_metadata;
  grpc_byte_buffer *pending_send_message;
  grpc_byte_buffer *pending_recv_message;
  grpc_status_code status;
  grpc_slice status_details;
  const char *error_string;
  int shape;
  int side;
  int owns_cq;
  int shared_cq;
  int send_started;
  int send_closed;
  int recv_initial_done;
  int recv_closed;
  int status_received;
  int closed;
  int open_pending;
  int send_pending;
  int recv_pending;
  int status_pending;
  int close_send_pending;
  int retired_pending;
  int send_tag;
  int recv_tag;
  int status_tag;
};


static cspp_optional_library grpc_library =
    CSPP_OPTIONAL_LIBRARY_INIT("grpc");
static cspp_optional_library gpr_library =
    CSPP_OPTIONAL_LIBRARY_INIT("gpr");
static pthread_once_t grpc_once = PTHREAD_ONCE_INIT;
static int grpc_available_flag;
static unsigned grpc_capabilities;
static grpc_completion_queue *grpc_driver_cq = NULL;
static pthread_t grpc_driver_thread;
static int grpc_driver_fd = -1;
static int grpc_driver_write_fd = -1;
static int grpc_driver_started;
static int grpc_driver_shutdown;
static pthread_mutex_t grpc_completed_mutex = PTHREAD_MUTEX_INITIALIZER;
static cspp_grpc_completed_tag *grpc_completed_head;
static cspp_grpc_completed_tag *grpc_completed_tail;
static cspp_grpc_retired_tag *grpc_retired_head;


static int grpc_initialized = 0;

static ptr make_call_error_status(grpc_call_error error);
static void cleanup_unary_call(cspp_grpc_unary_call *op);
static void cleanup_grpc_stream(cspp_grpc_stream *stream);

static ptr make_status(const char *tag, ptr value) {
  ptr v = Smake_vector(2, Sfalse);
  Svector_set(v, 0, Sstring_to_symbol(tag));
  Svector_set(v, 1, value);
  return v;
}

static ptr make_error_status_message(const char *msg) {
  return make_status("error", msg == NULL ? Sstring("gRPC error") : Sstring(msg));
}

static ptr make_would_block_status(void) {
  return make_status("would-block", Sfalse);
}

static ptr make_handle(uptr handle) { return Sunsigned(handle); }



static int grpc_enqueue_completed_tag(void *tag, int success) {
  cspp_grpc_completed_tag *node =
      (cspp_grpc_completed_tag *)malloc(sizeof(*node));
  cspp_grpc_retired_tag **retired_link;
  cspp_grpc_retired_tag *retired;
  if (node == NULL) return 0;
  node->tag = tag;
  node->success = success;
  node->next = NULL;
  pthread_mutex_lock(&grpc_completed_mutex);
  retired_link = &grpc_retired_head;
  while (*retired_link != NULL && (*retired_link)->tag != tag)
    retired_link = &(*retired_link)->next;
  retired = *retired_link;
  if (retired != NULL) *retired_link = retired->next;
  if (retired != NULL) {
    pthread_mutex_unlock(&grpc_completed_mutex);
    free(node);
    retired->cleanup(retired->owner);
    free(retired);
    return 0;
  }
  if (grpc_completed_tail == NULL) grpc_completed_head = node;
  else grpc_completed_tail->next = node;
  grpc_completed_tail = node;
  pthread_mutex_unlock(&grpc_completed_mutex);
  return 1;
}

static void grpc_consume_driver_notification(void) {
#ifdef __linux__
  uint64_t count = 0;
  if (grpc_driver_fd >= 0) {
    ssize_t n;
    do {
      n = read(grpc_driver_fd, &count, sizeof(count));
    } while (n < 0 && errno == EINTR);
    if (n == (ssize_t)sizeof(count) && count > 1) {
      uint64_t remaining = count - 1;
      while (write(grpc_driver_write_fd, &remaining, sizeof(remaining)) < 0 &&
             errno == EINTR) {}
    }
  }
#else
  unsigned char byte;
  if (grpc_driver_fd >= 0) {
    while (read(grpc_driver_fd, &byte, 1) < 0 && errno == EINTR) {}
  }
#endif
}

static void grpc_retire_tag(void *tag, void *owner, void (*cleanup)(void *)) {
  cspp_grpc_completed_tag **completed_link;
  cspp_grpc_completed_tag *completed;
  cspp_grpc_retired_tag *retired;
  pthread_mutex_lock(&grpc_completed_mutex);
  completed_link = &grpc_completed_head;
  while (*completed_link != NULL && (*completed_link)->tag != tag)
    completed_link = &(*completed_link)->next;
  completed = *completed_link;
  if (completed != NULL) {
    *completed_link = completed->next;
    if (grpc_completed_tail == completed) grpc_completed_tail = NULL;
    if (grpc_completed_head != NULL && grpc_completed_tail == NULL) {
      grpc_completed_tail = grpc_completed_head;
      while (grpc_completed_tail->next != NULL)
        grpc_completed_tail = grpc_completed_tail->next;
    }
    pthread_mutex_unlock(&grpc_completed_mutex);
    free(completed);
    grpc_consume_driver_notification();
    cleanup(owner);
    return;
  }
  retired = (cspp_grpc_retired_tag *)malloc(sizeof(*retired));
  if (retired == NULL) {
    pthread_mutex_unlock(&grpc_completed_mutex);
    return;
  }
  retired->tag = tag;
  retired->owner = owner;
  retired->cleanup = cleanup;
  retired->next = grpc_retired_head;
  grpc_retired_head = retired;
  pthread_mutex_unlock(&grpc_completed_mutex);
}

static int grpc_take_completed_tag(void *tag, int *success) {
  cspp_grpc_completed_tag **link;
  cspp_grpc_completed_tag *node;
  pthread_mutex_lock(&grpc_completed_mutex);
  link = &grpc_completed_head;
  while (*link != NULL && (*link)->tag != tag) link = &(*link)->next;
  node = *link;
  if (node != NULL) {
    *link = node->next;
    if (grpc_completed_tail == node) {
      grpc_completed_tail = grpc_completed_head;
      while (grpc_completed_tail != NULL && grpc_completed_tail->next != NULL)
        grpc_completed_tail = grpc_completed_tail->next;
    }
  }
  pthread_mutex_unlock(&grpc_completed_mutex);
  if (node == NULL) return 0;
  grpc_consume_driver_notification();
  *success = node->success;
  free(node);
  return 1;
}

static void *grpc_completion_driver_main(void *unused) {
  (void)unused;
  for (;;) {
    grpc_event event = grpc_completion_queue_next(
        grpc_driver_cq, gpr_inf_future(GPR_CLOCK_REALTIME), NULL);
    if (event.type == GRPC_QUEUE_SHUTDOWN) break;
    if (event.type == GRPC_OP_COMPLETE &&
        grpc_enqueue_completed_tag(event.tag, event.success) &&
        grpc_driver_write_fd >= 0) {
#ifdef __linux__
      uint64_t one = 1;
      while (write(grpc_driver_write_fd, &one, sizeof(one)) < 0 && errno == EINTR) {}
#else
      unsigned char one = 1;
      while (write(grpc_driver_write_fd, &one, 1) < 0 && errno == EINTR) {}
#endif
    }
  }
  return NULL;
}

static void shutdown_grpc_completion_driver(void) {
  cspp_grpc_completed_tag *node;
  cspp_grpc_retired_tag *retired;
  if (grpc_driver_shutdown) return;
  grpc_driver_shutdown = 1;
  if (grpc_driver_started) {
    grpc_completion_queue_shutdown(grpc_driver_cq);
    (void)pthread_join(grpc_driver_thread, NULL);
    grpc_driver_started = 0;
  }
  if (grpc_driver_cq != NULL) {
    grpc_completion_queue_destroy(grpc_driver_cq);
    grpc_driver_cq = NULL;
  }
  if (grpc_driver_fd >= 0) close(grpc_driver_fd);
  if (grpc_driver_write_fd >= 0 && grpc_driver_write_fd != grpc_driver_fd)
    close(grpc_driver_write_fd);
  grpc_driver_fd = -1;
  grpc_driver_write_fd = -1;
  pthread_mutex_lock(&grpc_completed_mutex);
  node = grpc_completed_head;
  retired = grpc_retired_head;
  grpc_completed_head = NULL;
  grpc_completed_tail = NULL;
  grpc_retired_head = NULL;
  pthread_mutex_unlock(&grpc_completed_mutex);
  while (node != NULL) {
    cspp_grpc_completed_tag *next = node->next;
    free(node);
    node = next;
  }
  while (retired != NULL) {
    cspp_grpc_retired_tag *next = retired->next;
    retired->cleanup(retired->owner);
    free(retired);
    retired = next;
  }
  if (grpc_initialized) {
    grpc_shutdown();
    grpc_initialized = 0;
  }
}

static int start_grpc_completion_driver(void) {
#ifndef __linux__
  int pipefd[2] = {-1, -1};
#endif
  if (grpc_driver_started) return 1;
  grpc_driver_cq = grpc_completion_queue_create_for_next(NULL);
  if (grpc_driver_cq == NULL) return 0;
#ifdef __linux__
  grpc_driver_fd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
  grpc_driver_write_fd = grpc_driver_fd;
#else
  if (pipe(pipefd) == 0) {
    grpc_driver_fd = pipefd[0];
    grpc_driver_write_fd = pipefd[1];
    (void)fcntl(grpc_driver_fd, F_SETFL, fcntl(grpc_driver_fd, F_GETFL) | O_NONBLOCK);
    (void)fcntl(grpc_driver_write_fd, F_SETFL,
                fcntl(grpc_driver_write_fd, F_GETFL) | O_NONBLOCK);
    (void)fcntl(grpc_driver_fd, F_SETFD, FD_CLOEXEC);
    (void)fcntl(grpc_driver_write_fd, F_SETFD, FD_CLOEXEC);
  }
#endif
  if (grpc_driver_fd < 0 ||
      pthread_create(&grpc_driver_thread, NULL, grpc_completion_driver_main, NULL) != 0) {
    if (grpc_driver_fd >= 0) close(grpc_driver_fd);
    if (grpc_driver_write_fd >= 0 && grpc_driver_write_fd != grpc_driver_fd)
      close(grpc_driver_write_fd);
    grpc_driver_fd = -1;
    grpc_driver_write_fd = -1;
    grpc_completion_queue_shutdown(grpc_driver_cq);
    grpc_completion_queue_destroy(grpc_driver_cq);
    grpc_driver_cq = NULL;
    return 0;
  }
  grpc_driver_started = 1;
  (void)atexit(shutdown_grpc_completion_driver);
  return 1;
}

static void initialize_grpc(void) {
  const char *version;
  unsigned major;
  unsigned minor;
  unsigned patch;

  version = grpc_version_string();
  if (version == NULL ||
      sscanf(version, "%u.%u.%u", &major, &minor, &patch) != 3) {
    cspp_optional_library_fail(
        &grpc_library, "grpc: unable to parse runtime version %s",
        version == NULL ? "(null)" : version);
    return;
  }
  cspp_optional_library_set_version(&grpc_library, version);
  if (major != 54 && major != 56) {
    cspp_optional_library_fail(
        &grpc_library,
        "grpc: runtime ABI major %u (version %u.%u.%u) requires major 54 or 56",
        major, major, minor, patch);
    return;
  }
  if (!grpc_initialized) { grpc_init(); grpc_initialized = 1; }
  if (!start_grpc_completion_driver()) {
    cspp_optional_library_fail(&grpc_library, "grpc: failed to start completion driver");
    return;
  }
  grpc_capabilities = 3U;
  grpc_available_flag = 1;
}

static int grpc_available(void) {
  pthread_once(&grpc_once, initialize_grpc);
  return grpc_available_flag;
}

const cspp_optional_library *cspp_net_grpc_library(void) {
  (void)grpc_available();
  if (grpc_library.error[0] != '\0') return &grpc_library;
  if (gpr_library.error[0] != '\0') return &gpr_library;
  return &grpc_library;
}

unsigned cspp_net_grpc_capabilities(void) {
  (void)grpc_available();
  return grpc_capabilities;
}

int cspp_net_grpc_driver_fd(void) {
  (void)grpc_available();
  return grpc_driver_fd;
}

ptr cspp_net_grpc_driver_drain(void) {
#ifdef __linux__
  uint64_t count = 0;
  if (grpc_driver_fd >= 0) {
    while (read(grpc_driver_fd, &count, sizeof(count)) < 0 && errno == EINTR) {}
  }
  return Sunsigned64(count);
#else
  unsigned char buffer[256];
  uint64_t count = 0;
  ssize_t n;
  if (grpc_driver_fd >= 0) {
    do {
      n = read(grpc_driver_fd, buffer, sizeof(buffer));
      if (n > 0) count += (uint64_t)n;
    } while (n > 0 || (n < 0 && errno == EINTR));
  }
  return Sunsigned64(count);
#endif
}

static gpr_timespec make_deadline(int timeout_ms) {
  if (timeout_ms <= 0) return gpr_inf_future(GPR_CLOCK_REALTIME);
  return gpr_time_add(gpr_now(GPR_CLOCK_REALTIME),
                        gpr_time_from_millis((int64_t)timeout_ms, GPR_TIMESPAN));
}

static gpr_timespec make_immediate_deadline(void) {
  return gpr_time_add(gpr_now(GPR_CLOCK_REALTIME),
                        gpr_time_from_millis(0, GPR_TIMESPAN));
}

static char *copy_scheme_string(ptr str) {
  iptr n;
  char *out;
  iptr i;
  if (!Sstringp(str)) return NULL;
  n = Sstring_length(str);
  out = (char *)malloc((size_t)n + 1);
  if (out == NULL) return NULL;
  for (i = 0; i < n; i += 1) {
    uint32_t c = (uint32_t)Sstring_ref(str, i);
    if (c > 255) {
      free(out);
      return NULL;
    }
    out[i] = (char)c;
  }
  out[n] = '\0';
  return out;
}

static ptr bytevector_from_slice(grpc_slice slice) {
  ptr out = Smake_bytevector((iptr)GRPC_SLICE_LENGTH(slice), 0);
  if (GRPC_SLICE_LENGTH(slice) > 0) {
    memcpy(Sbytevector_data(out), GRPC_SLICE_START_PTR(slice), GRPC_SLICE_LENGTH(slice));
  }
  return out;
}

static ptr maybe_bytevector_from_buffer(grpc_byte_buffer *buffer) {
  grpc_byte_buffer_reader reader;
  grpc_slice slice;
  ptr out;

  if (buffer == NULL) return Sfalse;
  if (!grpc_byte_buffer_reader_init(&reader, buffer)) return Sfalse;
  slice = grpc_byte_buffer_reader_readall(&reader);
  out = bytevector_from_slice(slice);
  grpc_slice_unref(slice);
  grpc_byte_buffer_reader_destroy(&reader);
  return out;
}

static ptr maybe_string_from_slice(grpc_slice slice) {
  size_t n = GRPC_SLICE_LENGTH(slice);
  char *buf = (char *)malloc(n + 1);
  ptr out;
  if (buf == NULL) return Sstring("");
  if (n > 0) memcpy(buf, GRPC_SLICE_START_PTR(slice), n);
  buf[n] = '\0';
  out = Sstring(buf);
  free(buf);
  return out;
}

static ptr make_error_status_from_slice(grpc_slice slice) {
  size_t n = GRPC_SLICE_LENGTH(slice);
  char *buf;
  ptr out;
  if (n == 0) return make_error_status_message("gRPC stream failed");
  buf = (char *)malloc(n + 1);
  if (buf == NULL) return make_error_status_message("gRPC stream failed");
  memcpy(buf, GRPC_SLICE_START_PTR(slice), n);
  buf[n] = '\0';
  out = make_error_status_message(buf);
  free(buf);
  return out;
}

static ptr metadata_array_to_scheme(const grpc_metadata_array *array) {
  ptr head = Snil;
  ptr tail = Snil;
  size_t i;
  for (i = 0; i < array->count; i += 1) {
    ptr key = maybe_string_from_slice(array->metadata[i].key);
    ptr value = bytevector_from_slice(array->metadata[i].value);
    ptr entry = Scons(key, value);
    ptr cell = Scons(entry, Snil);
    if (Snullp(head)) {
      head = cell;
      tail = cell;
    } else {
      Scdr(tail) = cell;
      tail = cell;
    }
  }
  return head;
}

static void free_metadata_array(grpc_metadata *metadata, size_t count) {
  size_t i;
  if (metadata == NULL) return;
  for (i = 0; i < count; i += 1) {
    grpc_slice_unref(metadata[i].key);
    grpc_slice_unref(metadata[i].value);
  }
  free(metadata);
}

static int scheme_metadata_to_grpc(ptr metadata_ls, grpc_metadata **out, size_t *count,
                                   const char **error_message) {
  size_t n = 0;
  ptr ls = metadata_ls;
  grpc_metadata *metadata;
  size_t i = 0;

  while (!Snullp(ls)) {
    if (!Spairp(ls)) {
      *error_message = "invalid gRPC metadata list";
      return 0;
    }
    n += 1;
    ls = Scdr(ls);
  }

  if (n == 0) {
    *out = NULL;
    *count = 0;
    return 1;
  }

  metadata = (grpc_metadata *)calloc(n, sizeof(grpc_metadata));
  if (metadata == NULL) {
    *error_message = "out of memory";
    return 0;
  }

  ls = metadata_ls;
  while (!Snullp(ls)) {
    ptr entry = Scar(ls);
    char *key_buf;
    if (!Spairp(entry) || !Sstringp(Scar(entry)) || !Sbytevectorp(Scdr(entry))) {
      free_metadata_array(metadata, i);
      *error_message = "metadata entries must be (string . bytevector) pairs";
      return 0;
    }
    key_buf = copy_scheme_string(Scar(entry));
    if (key_buf == NULL) {
      free_metadata_array(metadata, i);
      *error_message = "invalid gRPC metadata key";
      return 0;
    }
    metadata[i].key = grpc_slice_from_copied_string(key_buf);
    metadata[i].value = grpc_slice_from_copied_buffer((const char *)Sbytevector_data(Scdr(entry)),
                                                        (size_t)Sbytevector_length(Scdr(entry)));
    free(key_buf);
    i += 1;
    ls = Scdr(ls);
  }

  *out = metadata;
  *count = n;
  return 1;
}

static grpc_byte_buffer *make_request_buffer(ptr payload, int start, int stop) {
  grpc_slice slice;
  grpc_byte_buffer *buffer;
  if (payload == Sfalse) return NULL;
  slice = grpc_slice_from_copied_buffer((const char *)Sbytevector_data(payload) + start,
                                          (size_t)(stop - start));
  buffer = grpc_raw_byte_buffer_create(&slice, 1);
  grpc_slice_unref(slice);
  return buffer;
}

static ptr make_response_vector(ptr payload, ptr metadata, grpc_status_code status,
                                const char *message, ptr details) {
  ptr out = Smake_vector(5, Sfalse);
  Svector_set(out, 0, payload);
  Svector_set(out, 1, metadata);
  Svector_set(out, 2, Sinteger((iptr)status));
  Svector_set(out, 3, Sstring(message == NULL ? "" : message));
  Svector_set(out, 4, details);
  return out;
}

static ptr make_request_vector(uptr handle, ptr method, ptr payload, ptr metadata) {
  ptr out = Smake_vector(4, Sfalse);
  Svector_set(out, 0, make_handle(handle));
  Svector_set(out, 1, method);
  Svector_set(out, 2, payload);
  Svector_set(out, 3, metadata);
  return out;
}

static ptr make_stream_request_vector(uptr handle, ptr method, ptr metadata) {
  ptr out = Smake_vector(3, Sfalse);
  Svector_set(out, 0, make_handle(handle));
  Svector_set(out, 1, method);
  Svector_set(out, 2, metadata);
  return out;
}

static void cleanup_unary_call(cspp_grpc_unary_call *op) {
  if (op == NULL) return;
  if (op->call != NULL) {
    (void)grpc_call_cancel(op->call, NULL);
  }
  if (op->recv_message != NULL) {
    grpc_byte_buffer_destroy(op->recv_message);
    op->recv_message = NULL;
  }
  if (op->send_message != NULL) {
    grpc_byte_buffer_destroy(op->send_message);
    op->send_message = NULL;
  }
  grpc_metadata_array_destroy(&op->recv_initial_metadata);
  grpc_metadata_array_destroy(&op->recv_trailing_metadata);
  if (GRPC_SLICE_LENGTH(op->status_details) > 0) {
    grpc_slice_unref(op->status_details);
  }
  if (op->error_string != NULL) {
    gpr_free((void *)op->error_string);
    op->error_string = NULL;
  }
  free_metadata_array(op->send_metadata, op->send_metadata_count);
  op->send_metadata = NULL;
  op->send_metadata_count = 0;
  if (op->call != NULL) {
    grpc_call_unref(op->call);
    op->call = NULL;
  }
  if (op->cq != NULL && op->owns_cq) {
    grpc_completion_queue_shutdown(op->cq);
    grpc_completion_queue_destroy(op->cq);
  }
  op->cq = NULL;
  free(op);
}

static void cleanup_grpc_stream(cspp_grpc_stream *stream) {
  if (stream == NULL) return;
  if (stream->call != NULL && stream->side == CSPP_GRPC_STREAM_SIDE_CLIENT &&
      !stream->closed) {
    (void)grpc_call_cancel(stream->call, NULL);
  }
  grpc_metadata_array_destroy(&stream->recv_initial_metadata);
  grpc_metadata_array_destroy(&stream->recv_trailing_metadata);
  if (GRPC_SLICE_LENGTH(stream->status_details) > 0) {
    grpc_slice_unref(stream->status_details);
  }
  if (stream->error_string != NULL) {
    gpr_free((void *)stream->error_string);
    stream->error_string = NULL;
  }
  if (stream->pending_recv_message != NULL) {
    grpc_byte_buffer_destroy(stream->pending_recv_message);
    stream->pending_recv_message = NULL;
  }
  if (stream->pending_send_message != NULL) {
    grpc_byte_buffer_destroy(stream->pending_send_message);
    stream->pending_send_message = NULL;
  }
  free_metadata_array(stream->send_metadata, stream->send_metadata_count);
  stream->send_metadata = NULL;
  stream->send_metadata_count = 0;
  if (stream->call != NULL) {
    grpc_call_unref(stream->call);
    stream->call = NULL;
  }
  if (stream->owns_cq && stream->cq != NULL) {
    grpc_completion_queue_shutdown(stream->cq);
    grpc_completion_queue_destroy(stream->cq);
    stream->cq = NULL;
  }
  stream->closed = 1;
  free(stream);
}

static void retire_grpc_stream_tag(void *owner) {
  cspp_grpc_stream *stream = (cspp_grpc_stream *)owner;
  if (__sync_sub_and_fetch(&stream->retired_pending, 1) == 0)
    cleanup_grpc_stream(stream);
}

static void retire_grpc_stream(cspp_grpc_stream *stream) {
  int pending = 0;
  int send_pending = stream->open_pending || stream->send_pending ||
                     stream->close_send_pending;
  if (send_pending) pending++;
  if (stream->recv_pending) pending++;
  if (stream->status_pending) pending++;
  if (stream->call != NULL) (void)grpc_call_cancel(stream->call, NULL);
  if (pending == 0) {
    cleanup_grpc_stream(stream);
    return;
  }
  stream->retired_pending = pending;
  if (send_pending)
    grpc_retire_tag(&stream->send_tag, stream, retire_grpc_stream_tag);
  if (stream->recv_pending)
    grpc_retire_tag(&stream->recv_tag, stream, retire_grpc_stream_tag);
  if (stream->status_pending)
    grpc_retire_tag(&stream->status_tag, stream, retire_grpc_stream_tag);
}

static grpc_event pluck_stream_event(cspp_grpc_stream *stream, void *tag) {
  return grpc_completion_queue_pluck(stream->cq, tag, gpr_inf_future(GPR_CLOCK_REALTIME), NULL);
}

static ptr wait_stream_complete(cspp_grpc_stream *stream, void *tag, const char *message) {
  if (stream->shared_cq) {
    int success = 0;
    for (;;) {
      struct pollfd pfd;
      if (grpc_take_completed_tag(tag, &success)) {
        if (success) return Strue;
        {
          ptr out = make_error_status_message(message);
          cleanup_grpc_stream(stream);
          return out;
        }
      }
      pfd.fd = grpc_driver_fd;
      pfd.events = POLLIN;
      pfd.revents = 0;
      if (poll(&pfd, 1, -1) < 0) {
        if (errno == EINTR) continue;
        return make_error_status_message("gRPC readiness wait failed");
      }
      grpc_consume_driver_notification();
    }
  }
  grpc_event ev = pluck_stream_event(stream, tag);
  if (ev.type != GRPC_OP_COMPLETE) {
    cleanup_grpc_stream(stream);
    return make_error_status_message(message);
  }
  return Strue;
}

static ptr init_grpc_stream(cspp_grpc_stream *stream, grpc_call *call, grpc_completion_queue *cq,
                            cspp_grpc_server *server, int side, int shape, int owns_cq) {
  memset(stream, 0, sizeof(*stream));
  stream->call = call;
  stream->cq = cq;
  stream->server = server;
  stream->side = side;
  stream->shape = shape;
  stream->owns_cq = owns_cq;
  stream->status = GRPC_STATUS_UNKNOWN;
  stream->status_details = grpc_empty_slice();
  grpc_metadata_array_init(&stream->recv_initial_metadata);
  grpc_metadata_array_init(&stream->recv_trailing_metadata);
  return Strue;
}

static ptr receive_stream_status(cspp_grpc_stream *stream) {
  grpc_op ops[1];
  grpc_call_error err;
  if (stream->status_received) {
    if (stream->status == GRPC_STATUS_OK) return Strue;
    if (GRPC_SLICE_LENGTH(stream->status_details) > 0) {
      return make_error_status_message((const char *)GRPC_SLICE_START_PTR(stream->status_details));
    }
    if (stream->error_string != NULL) return make_error_status_message(stream->error_string);
    return make_error_status_message("gRPC stream failed");
  }
  if (!stream->status_pending) {
    memset(ops, 0, sizeof(ops));
    ops[0].op = GRPC_OP_RECV_STATUS_ON_CLIENT;
    ops[0].data.recv_status_on_client.trailing_metadata = &stream->recv_trailing_metadata;
    ops[0].data.recv_status_on_client.status = &stream->status;
    ops[0].data.recv_status_on_client.status_details = &stream->status_details;
    ops[0].data.recv_status_on_client.error_string = &stream->error_string;
    err = grpc_call_start_batch(stream->call, ops, 1, &stream->status_tag, NULL);
    if (err != GRPC_CALL_OK) return make_call_error_status(err);
    stream->status_pending = 1;
    if (stream->shared_cq) return make_would_block_status();
  }
  if (stream->shared_cq) {
    int success = 0;
    if (!grpc_take_completed_tag(&stream->status_tag, &success))
      return make_would_block_status();
    stream->status_pending = 0;
    if (!success) return make_error_status_message("gRPC stream status receive failed");
  } else {
    ptr ans = wait_stream_complete(stream, &stream->status_tag,
                                   "unexpected gRPC client status event");
    if (ans != Strue) return ans;
    stream->status_pending = 0;
  }
  stream->status_received = 1;
  if (stream->status == GRPC_STATUS_OK) return Strue;
  if (GRPC_SLICE_LENGTH(stream->status_details) > 0) {
    return make_error_status_from_slice(stream->status_details);
  }
  if (stream->error_string != NULL) return make_error_status_message(stream->error_string);
  return make_error_status_message("gRPC stream failed");
}

static ptr stream_send_message(cspp_grpc_stream *stream, ptr payload, int start, int stop) {
  grpc_op ops[2];
  grpc_byte_buffer *send_message;
  grpc_call_error err;
  size_t nops = 0;

  if (stream == NULL || stream->call == NULL) return make_error_status_message("invalid gRPC stream");
  if (stream->closed || stream->send_closed) return make_error_status_message("gRPC stream send side is closed");

  if (stream->send_pending) {
    int success = 0;
    if (!grpc_take_completed_tag(&stream->send_tag, &success))
      return make_would_block_status();
    stream->send_pending = 0;
    if (stream->pending_send_message != NULL) {
      grpc_byte_buffer_destroy(stream->pending_send_message);
      stream->pending_send_message = NULL;
    }
    if (!success) return make_error_status_message("gRPC stream send failed");
    stream->send_started = 1;
    return Strue;
  }

  memset(ops, 0, sizeof(ops));
  if (!stream->send_started) {
    ops[nops].op = GRPC_OP_SEND_INITIAL_METADATA;
    ops[nops].data.send_initial_metadata.count = stream->send_metadata_count;
    ops[nops].data.send_initial_metadata.metadata = stream->send_metadata;
    nops += 1;
  }

  send_message = make_request_buffer(payload, start, stop);
  stream->pending_send_message = send_message;
  ops[nops].op = GRPC_OP_SEND_MESSAGE;
  ops[nops].data.send_message.send_message = send_message;
  nops += 1;

  err = grpc_call_start_batch(stream->call, ops, nops, &stream->send_tag, NULL);
  if (err != GRPC_CALL_OK) {
    if (stream->pending_send_message != NULL) {
      grpc_byte_buffer_destroy(stream->pending_send_message);
      stream->pending_send_message = NULL;
    }
    return make_call_error_status(err);
  }
  if (stream->shared_cq) {
    stream->send_pending = 1;
    return make_would_block_status();
  }
  {
    ptr ans = wait_stream_complete(stream, &stream->send_tag,
                                   "unexpected gRPC stream send event");
    if (ans != Strue) return ans;
  }
  if (stream->pending_send_message != NULL) {
    grpc_byte_buffer_destroy(stream->pending_send_message);
    stream->pending_send_message = NULL;
  }
  stream->send_started = 1;
  return Strue;
}

static ptr stream_finish_server(cspp_grpc_stream *stream, ptr payload, int start, int stop,
                                int status_code, const char *status_message, ptr metadata_ls) {
  grpc_metadata *metadata = NULL;
  size_t metadata_count = 0;
  const char *metadata_error = NULL;
  grpc_byte_buffer *send_message = NULL;
  grpc_slice status_slice;
  grpc_op ops[3];
  grpc_call_error err;
  size_t nops = 0;

  if (stream == NULL || stream->call == NULL) return make_error_status_message("invalid gRPC stream");
  if (stream->side != CSPP_GRPC_STREAM_SIDE_SERVER)
    return make_error_status_message("gRPC stream finish is only valid on server streams");
  if (stream->closed || stream->send_closed) return Strue;

  if (!scheme_metadata_to_grpc(metadata_ls, &metadata, &metadata_count, &metadata_error)) {
    return make_error_status_message(metadata_error);
  }

  memset(ops, 0, sizeof(ops));
  if (!stream->send_started) {
    ops[nops].op = GRPC_OP_SEND_INITIAL_METADATA;
    ops[nops].data.send_initial_metadata.count = 0;
    ops[nops].data.send_initial_metadata.metadata = NULL;
    nops += 1;
  }
  if (payload != Sfalse) {
    send_message = make_request_buffer(payload, start, stop);
    ops[nops].op = GRPC_OP_SEND_MESSAGE;
    ops[nops].data.send_message.send_message = send_message;
    nops += 1;
  }
  status_slice = grpc_slice_from_copied_string(status_message == NULL ? "" : status_message);
  ops[nops].op = GRPC_OP_SEND_STATUS_FROM_SERVER;
  ops[nops].data.send_status_from_server.trailing_metadata_count = metadata_count;
  ops[nops].data.send_status_from_server.trailing_metadata = metadata;
  ops[nops].data.send_status_from_server.status = (grpc_status_code)status_code;
  ops[nops].data.send_status_from_server.status_details = &status_slice;
  nops += 1;

  err = grpc_call_start_batch(stream->call, ops, nops, &stream->status_tag, NULL);
  if (err != GRPC_CALL_OK) {
    grpc_slice_unref(status_slice);
    if (send_message != NULL) grpc_byte_buffer_destroy(send_message);
    free_metadata_array(metadata, metadata_count);
    return make_call_error_status(err);
  }
  {
    ptr ans = wait_stream_complete(stream, &stream->status_tag,
                                   "unexpected gRPC server stream completion event");
    grpc_slice_unref(status_slice);
    if (send_message != NULL) grpc_byte_buffer_destroy(send_message);
    free_metadata_array(metadata, metadata_count);
    if (ans != Strue) return ans;
  }
  stream->send_started = 1;
  stream->send_closed = 1;
  return Strue;
}

static ptr finalize_unary_call(cspp_grpc_unary_call *op) {
  ptr payload = maybe_bytevector_from_buffer(op->recv_message);
  ptr metadata = metadata_array_to_scheme(&op->recv_trailing_metadata);
  ptr message = Sstring("");
  ptr details = Smake_bytevector(0, 0);
  ptr response;

  if (GRPC_SLICE_LENGTH(op->status_details) > 0) {
    message = maybe_string_from_slice(op->status_details);
    details = bytevector_from_slice(op->status_details);
  } else if (op->error_string != NULL) {
    message = Sstring(op->error_string);
  }

  response = make_response_vector(payload, metadata, op->status, "", details);
  Svector_set(response, 3, message);
  cleanup_unary_call(op);
  return response;
}

static ptr make_call_error_status(grpc_call_error error) {
  const char *msg = 0 ? NULL : grpc_call_error_to_string(error);
  return make_error_status_message(msg == NULL ? "gRPC call error" : msg);
}

static ptr start_unary_call(grpc_channel *channel, const char *method, ptr payload, int start,
                            int stop, ptr metadata_ls, int timeout_ms, int blocking) {
  grpc_completion_queue *cq;
  grpc_slice method_slice;
  grpc_call *call;
  grpc_op ops[6];
  grpc_byte_buffer *send_message;
  grpc_call_error err;
  cspp_grpc_unary_call *op;
  const char *metadata_error = NULL;
  size_t nops = 0;

  if (!grpc_available())
    return make_error_status_message(cspp_optional_library_error(
        (cspp_optional_library *)cspp_net_grpc_library()));
  if (channel == NULL) return make_error_status_message("invalid gRPC channel");

  cq = blocking ? grpc_completion_queue_create_for_pluck(NULL) : grpc_driver_cq;
  if (cq == NULL) return make_error_status_message("failed to acquire gRPC completion queue");

  method_slice = grpc_slice_from_copied_string(method);
  call = grpc_channel_create_call(channel, NULL, GRPC_PROPAGATE_DEFAULTS, cq, method_slice, NULL,
                                    make_deadline(timeout_ms), NULL);
  grpc_slice_unref(method_slice);
  if (call == NULL) {
    if (blocking) {
      grpc_completion_queue_shutdown(cq);
      grpc_completion_queue_destroy(cq);
    }
    return make_error_status_message("failed to create gRPC call");
  }

  op = (cspp_grpc_unary_call *)calloc(1, sizeof(cspp_grpc_unary_call));
  if (op == NULL) {
    grpc_call_unref(call);
    if (blocking) {
      grpc_completion_queue_shutdown(cq);
      grpc_completion_queue_destroy(cq);
    }
    return make_error_status_message("out of memory");
  }

  op->cq = cq;
  op->owns_cq = blocking;
  op->call = call;
  grpc_metadata_array_init(&op->recv_initial_metadata);
  grpc_metadata_array_init(&op->recv_trailing_metadata);
  op->recv_message = NULL;
  op->status = GRPC_STATUS_UNKNOWN;
  op->status_details = grpc_empty_slice();
  op->error_string = NULL;

  if (!scheme_metadata_to_grpc(metadata_ls, &op->send_metadata, &op->send_metadata_count,
                               &metadata_error)) {
    cleanup_unary_call(op);
    return make_error_status_message(metadata_error);
  }

  memset(ops, 0, sizeof(ops));
  send_message = make_request_buffer(payload, start, stop);
  op->send_message = send_message;

  ops[nops].op = GRPC_OP_SEND_INITIAL_METADATA;
  ops[nops].data.send_initial_metadata.count = op->send_metadata_count;
  ops[nops].data.send_initial_metadata.metadata = op->send_metadata;
  nops += 1;
  if (send_message != NULL) {
    ops[nops].op = GRPC_OP_SEND_MESSAGE;
    ops[nops].data.send_message.send_message = send_message;
    nops += 1;
  }
  ops[nops].op = GRPC_OP_SEND_CLOSE_FROM_CLIENT;
  nops += 1;
  ops[nops].op = GRPC_OP_RECV_INITIAL_METADATA;
  ops[nops].data.recv_initial_metadata.recv_initial_metadata = &op->recv_initial_metadata;
  nops += 1;
  ops[nops].op = GRPC_OP_RECV_MESSAGE;
  ops[nops].data.recv_message.recv_message = &op->recv_message;
  nops += 1;
  ops[nops].op = GRPC_OP_RECV_STATUS_ON_CLIENT;
  ops[nops].data.recv_status_on_client.trailing_metadata = &op->recv_trailing_metadata;
  ops[nops].data.recv_status_on_client.status = &op->status;
  ops[nops].data.recv_status_on_client.status_details = &op->status_details;
  ops[nops].data.recv_status_on_client.error_string = &op->error_string;
  nops += 1;

  err = grpc_call_start_batch(call, ops, nops, op, NULL);
  if (err != GRPC_CALL_OK) {
    cleanup_unary_call(op);
    return make_call_error_status(err);
  }

  if (blocking) {
    grpc_event ev = grpc_completion_queue_pluck(cq, op, gpr_inf_future(GPR_CLOCK_REALTIME), NULL);
    if (ev.type != GRPC_OP_COMPLETE) {
      cleanup_unary_call(op);
      return make_error_status_message("unexpected gRPC completion event");
    }
    return finalize_unary_call(op);
  }

  return make_handle((uptr)op);
}

static void cleanup_server_call(cspp_grpc_server_call *call) {
  if (call == NULL) return;
  if (call->request_payload != NULL) {
    grpc_byte_buffer_destroy(call->request_payload);
    call->request_payload = NULL;
  }
  if (call->call != NULL) {
    grpc_call_unref(call->call);
    call->call = NULL;
  }
  grpc_metadata_array_destroy(&call->request_metadata);
  grpc_call_details_destroy(&call->details);
  free(call);
}

ptr cspp_net_grpc_channel_open(const char *target) {
  grpc_channel_credentials *creds;
  grpc_channel *channel;

  if (!grpc_available())
    return make_error_status_message(cspp_optional_library_error(
        (cspp_optional_library *)cspp_net_grpc_library()));
  creds = grpc_insecure_credentials_create();
  if (creds == NULL) return make_error_status_message("failed to create insecure gRPC credentials");
  channel = grpc_channel_create(target, creds, NULL);
  grpc_channel_credentials_release(creds);
  if (channel == NULL) return make_error_status_message("failed to create gRPC channel");
  return make_handle((uptr)channel);
}

ptr cspp_net_grpc_channel_open_tls(const char *target, const char *root_certs,
                                     const char *certificate_chain, const char *private_key) {
  grpc_channel_credentials *creds;
  grpc_channel *channel;
  grpc_ssl_pem_key_cert_pair pair;
  grpc_ssl_pem_key_cert_pair *pair_ptr = NULL;
  if (!grpc_available())
    return make_error_status_message("gRPC TLS credentials are unavailable");
  memset(&pair, 0, sizeof(pair));
  if (certificate_chain != NULL && certificate_chain[0] != '\0' &&
      private_key != NULL && private_key[0] != '\0') {
    pair.cert_chain = certificate_chain;
    pair.private_key = private_key;
    pair_ptr = &pair;
  }
  creds = grpc_ssl_credentials_create(
      root_certs != NULL && root_certs[0] != '\0' ? root_certs : NULL,
      pair_ptr, NULL, NULL);
  if (creds == NULL) return make_error_status_message("failed to create gRPC TLS credentials");
  channel = grpc_channel_create(target, creds, NULL);
  grpc_channel_credentials_release(creds);
  if (channel == NULL) return make_error_status_message("failed to create gRPC TLS channel");
  return make_handle((uptr)channel);
}

ptr cspp_net_grpc_channel_close(uptr handle) {
  grpc_channel *channel = (grpc_channel *)handle;
  if (channel == NULL) return make_error_status_message("invalid gRPC channel");
  grpc_channel_destroy(channel);
  return Strue;
}

ptr cspp_net_grpc_server_open(const char *host, int port) {
  cspp_grpc_server *server;
  grpc_server_credentials *creds;
  char endpoint[256];
  int bound_port;
  ptr out;

  if (!grpc_available())
    return make_error_status_message(cspp_optional_library_error(
        (cspp_optional_library *)cspp_net_grpc_library()));
  server = (cspp_grpc_server *)calloc(1, sizeof(cspp_grpc_server));
  if (server == NULL) return make_error_status_message("out of memory");

  server->cq = grpc_completion_queue_create_for_pluck(NULL);
  server->server = grpc_server_create(NULL, NULL);
  if (server->cq == NULL || server->server == NULL) {
    if (server->server != NULL) grpc_server_destroy(server->server);
    if (server->cq != NULL) grpc_completion_queue_destroy(server->cq);
    free(server);
    return make_error_status_message("failed to create gRPC server");
  }

  grpc_server_register_completion_queue(server->server, server->cq, NULL);
  creds = grpc_insecure_server_credentials_create();
  if (creds == NULL) {
    grpc_server_destroy(server->server);
    grpc_completion_queue_destroy(server->cq);
    free(server);
    return make_error_status_message("failed to create insecure gRPC server credentials");
  }
  snprintf(endpoint, sizeof(endpoint), "%s:%d", host, port);
  bound_port = grpc_server_add_http2_port(server->server, endpoint, creds);
  grpc_server_credentials_release(creds);
  if (bound_port == 0) {
    grpc_server_destroy(server->server);
    grpc_completion_queue_destroy(server->cq);
    free(server);
    return make_error_status_message("failed to bind gRPC server");
  }
  grpc_server_start(server->server);
  server->port = bound_port;
  out = Smake_vector(2, Sfalse);
  Svector_set(out, 0, make_handle((uptr)server));
  Svector_set(out, 1, Sinteger(bound_port));
  return out;
}

ptr cspp_net_grpc_server_open_tls(const char *host, int port, const char *root_certs,
                                    const char *certificate_chain, const char *private_key) {
  cspp_grpc_server *server;
  grpc_server_credentials *creds;
  grpc_ssl_pem_key_cert_pair pair;
  char endpoint[256];
  int bound_port;
  ptr out;
  if (!grpc_available())
    return make_error_status_message("gRPC TLS server credentials are unavailable");
  if (certificate_chain == NULL || certificate_chain[0] == '\0' ||
      private_key == NULL || private_key[0] == '\0')
    return make_error_status_message("gRPC TLS server requires certificate and key");
  server = (cspp_grpc_server *)calloc(1, sizeof(*server));
  if (server == NULL) return make_error_status_message("out of memory");
  server->cq = grpc_completion_queue_create_for_pluck(NULL);
  server->server = grpc_server_create(NULL, NULL);
  if (server->cq == NULL || server->server == NULL) {
    if (server->server) grpc_server_destroy(server->server);
    if (server->cq) grpc_completion_queue_destroy(server->cq);
    free(server);
    return make_error_status_message("failed to create gRPC TLS server");
  }
  grpc_server_register_completion_queue(server->server, server->cq, NULL);
  pair.cert_chain = certificate_chain;
  pair.private_key = private_key;
  creds = grpc_ssl_server_credentials_create(
      root_certs != NULL && root_certs[0] != '\0' ? root_certs : NULL,
      &pair, 1, root_certs != NULL && root_certs[0] != '\0', NULL);
  if (creds == NULL) {
    grpc_server_destroy(server->server);
    grpc_completion_queue_destroy(server->cq);
    free(server);
    return make_error_status_message("failed to create gRPC TLS server credentials");
  }
  snprintf(endpoint, sizeof(endpoint), "%s:%d", host, port);
  bound_port = grpc_server_add_http2_port(server->server, endpoint, creds);
  grpc_server_credentials_release(creds);
  if (bound_port == 0) {
    grpc_server_destroy(server->server);
    grpc_completion_queue_destroy(server->cq);
    free(server);
    return make_error_status_message("failed to bind gRPC TLS server");
  }
  grpc_server_start(server->server);
  server->port = bound_port;
  out = Smake_vector(2, Sfalse);
  Svector_set(out, 0, make_handle((uptr)server));
  Svector_set(out, 1, Sinteger(bound_port));
  return out;
}

static void start_server_shutdown(cspp_grpc_server *server) {
  if (!server->shutdown_started) {
    grpc_server_shutdown_and_notify(server->server, server->cq, server);
    server->shutdown_started = 1;
  }
}

ptr cspp_net_grpc_server_stop_serving(uptr handle) {
  cspp_grpc_server *server = (cspp_grpc_server *)handle;
  if (server == NULL) return make_error_status_message("invalid gRPC server");
  start_server_shutdown(server);
  grpc_server_cancel_all_calls(server->server);
  return Strue;
}

ptr cspp_net_grpc_server_close(uptr handle) {
  cspp_grpc_server *server = (cspp_grpc_server *)handle;
  if (server == NULL) return make_error_status_message("invalid gRPC server");
  start_server_shutdown(server);
  (void)grpc_completion_queue_pluck(server->cq, server, gpr_inf_future(GPR_CLOCK_REALTIME), NULL);
  grpc_server_destroy(server->server);
  grpc_completion_queue_shutdown(server->cq);
  grpc_completion_queue_destroy(server->cq);
  free(server);
  return Strue;
}

ptr cspp_net_grpc_unary_call(uptr handle, const char *method, ptr payload, int start, int stop,
                               ptr metadata, int timeout_ms) {
  return start_unary_call((grpc_channel *)handle, method, payload, start, stop, metadata,
                          timeout_ms, 1);
}

ptr cspp_net_grpc_unary_start(uptr handle, const char *method, ptr payload, int start, int stop,
                                ptr metadata, int timeout_ms) {
  return start_unary_call((grpc_channel *)handle, method, payload, start, stop, metadata,
                          timeout_ms, 0);
}

ptr cspp_net_grpc_unary_poll(uptr handle) {
  cspp_grpc_unary_call *op = (cspp_grpc_unary_call *)handle;
  grpc_event ev;
  int success = 0;
  if (op == NULL) return make_error_status_message("invalid gRPC call handle");
  if (!op->owns_cq) {
    if (!grpc_take_completed_tag(op, &success)) return Sfalse;
    if (!success) {
      cleanup_unary_call(op);
      return make_error_status_message("gRPC unary operation failed");
    }
    return finalize_unary_call(op);
  }
  ev = grpc_completion_queue_pluck(op->cq, op, make_immediate_deadline(), NULL);
  if (ev.type == GRPC_QUEUE_TIMEOUT) return Sfalse;
  if (ev.type != GRPC_OP_COMPLETE) {
    cleanup_unary_call(op);
    return make_error_status_message("unexpected gRPC completion event");
  }
  return finalize_unary_call(op);
}

ptr cspp_net_grpc_unary_close(uptr handle) {
  cspp_grpc_unary_call *op = (cspp_grpc_unary_call *)handle;
  if (op == NULL) return Strue;
  if (op->owns_cq) cleanup_unary_call(op);
  else {
    if (op->call != NULL) (void)grpc_call_cancel(op->call, NULL);
    grpc_retire_tag(op, op, (void (*)(void *))cleanup_unary_call);
  }
  return Strue;
}

ptr cspp_net_grpc_server_request(uptr handle) {
  cspp_grpc_server *server = (cspp_grpc_server *)handle;
  cspp_grpc_server_call *call;
  grpc_call_error err;
  grpc_event ev;
  grpc_op ops[1];
  ptr method;
  ptr payload;
  ptr metadata;

  if (server == NULL) return make_error_status_message("invalid gRPC server");

  call = (cspp_grpc_server_call *)calloc(1, sizeof(cspp_grpc_server_call));
  if (call == NULL) return make_error_status_message("out of memory");

  call->server = server;
  grpc_call_details_init(&call->details);
  grpc_metadata_array_init(&call->request_metadata);

  err = grpc_server_request_call(server->server, &call->call, &call->details,
                                   &call->request_metadata, server->cq, server->cq, call);
  if (err != GRPC_CALL_OK) {
    cleanup_server_call(call);
    return make_call_error_status(err);
  }

  ev = grpc_completion_queue_pluck(server->cq, call, gpr_inf_future(GPR_CLOCK_REALTIME), NULL);
  if (ev.type != GRPC_OP_COMPLETE || !ev.success) {
    cleanup_server_call(call);
    return make_error_status_message("unexpected gRPC server accept event");
  }

  memset(ops, 0, sizeof(ops));
  ops[0].op = GRPC_OP_RECV_MESSAGE;
  ops[0].data.recv_message.recv_message = &call->request_payload;

  err = grpc_call_start_batch(call->call, ops, 1, call->call, NULL);
  if (err != GRPC_CALL_OK) {
    cleanup_server_call(call);
    return make_call_error_status(err);
  }

  ev = grpc_completion_queue_pluck(server->cq, call->call, gpr_inf_future(GPR_CLOCK_REALTIME),
                                     NULL);
  if (ev.type != GRPC_OP_COMPLETE) {
    cleanup_server_call(call);
    return make_error_status_message("unexpected gRPC request receive event");
  }

  method = maybe_string_from_slice(call->details.method);
  payload = maybe_bytevector_from_buffer(call->request_payload);
  metadata = metadata_array_to_scheme(&call->request_metadata);
  if (call->request_payload != NULL) {
    grpc_byte_buffer_destroy(call->request_payload);
    call->request_payload = NULL;
  }
  return make_request_vector((uptr)call, method, payload, metadata);
}

ptr cspp_net_grpc_server_respond(uptr handle, ptr payload, int start, int stop, int status_code,
                                   const char *status_message, ptr metadata_ls) {
  cspp_grpc_server_call *call = (cspp_grpc_server_call *)handle;
  grpc_metadata *metadata = NULL;
  size_t metadata_count = 0;
  grpc_byte_buffer *send_message = NULL;
  grpc_slice status_slice;
  grpc_op ops[3];
  grpc_call_error err;
  grpc_event ev;
  const char *metadata_error = NULL;
  size_t nops = 0;

  if (call == NULL || call->call == NULL) return make_error_status_message("invalid gRPC call");
  if (!scheme_metadata_to_grpc(metadata_ls, &metadata, &metadata_count, &metadata_error)) {
    cleanup_server_call(call);
    return make_error_status_message(metadata_error);
  }

  if (payload != Sfalse) send_message = make_request_buffer(payload, start, stop);
  status_slice = grpc_slice_from_copied_string(status_message == NULL ? "" : status_message);

  memset(ops, 0, sizeof(ops));
  ops[nops].op = GRPC_OP_SEND_INITIAL_METADATA;
  ops[nops].data.send_initial_metadata.count = 0;
  ops[nops].data.send_initial_metadata.metadata = NULL;
  nops += 1;
  if (send_message != NULL) {
    ops[nops].op = GRPC_OP_SEND_MESSAGE;
    ops[nops].data.send_message.send_message = send_message;
    nops += 1;
  }
  ops[nops].op = GRPC_OP_SEND_STATUS_FROM_SERVER;
  ops[nops].data.send_status_from_server.trailing_metadata_count = metadata_count;
  ops[nops].data.send_status_from_server.trailing_metadata = metadata;
  ops[nops].data.send_status_from_server.status = (grpc_status_code)status_code;
  ops[nops].data.send_status_from_server.status_details = &status_slice;
  nops += 1;

  err = grpc_call_start_batch(call->call, ops, nops, call, NULL);
  if (err != GRPC_CALL_OK) {
    grpc_slice_unref(status_slice);
    if (send_message != NULL) grpc_byte_buffer_destroy(send_message);
    free_metadata_array(metadata, metadata_count);
    cleanup_server_call(call);
    return make_call_error_status(err);
  }

  ev = grpc_completion_queue_pluck(call->server->cq, call, gpr_inf_future(GPR_CLOCK_REALTIME),
                                     NULL);
  grpc_slice_unref(status_slice);
  if (send_message != NULL) grpc_byte_buffer_destroy(send_message);
  free_metadata_array(metadata, metadata_count);
  if (ev.type != GRPC_OP_COMPLETE) {
    cleanup_server_call(call);
    return make_error_status_message("unexpected gRPC response completion event");
  }
  cleanup_server_call(call);
  return Strue;
}

static ptr start_grpc_stream(uptr handle, const char *method, int shape, ptr payload, int start,
                             int stop, ptr metadata_ls, int timeout_ms, int blocking) {
  grpc_channel *channel = (grpc_channel *)handle;
  grpc_completion_queue *cq;
  grpc_slice method_slice;
  grpc_call *call;
  cspp_grpc_stream *stream;
  grpc_op ops[3];
  grpc_byte_buffer *send_message = NULL;
  grpc_call_error err;
  const char *metadata_error = NULL;
  size_t nops = 0;

  if (!grpc_available())
    return make_error_status_message(cspp_optional_library_error(
        (cspp_optional_library *)cspp_net_grpc_library()));
  if (channel == NULL) return make_error_status_message("invalid gRPC channel");
  if (shape != CSPP_GRPC_STREAM_SHAPE_SERVER && shape != CSPP_GRPC_STREAM_SHAPE_CLIENT &&
      shape != CSPP_GRPC_STREAM_SHAPE_BIDI)
    return make_error_status_message("invalid gRPC stream shape");

  cq = blocking ? grpc_completion_queue_create_for_pluck(NULL) : grpc_driver_cq;
  if (cq == NULL) return make_error_status_message("failed to create gRPC completion queue");

  method_slice = grpc_slice_from_copied_string(method);
  call = grpc_channel_create_call(channel, NULL, GRPC_PROPAGATE_DEFAULTS, cq, method_slice, NULL,
                                    make_deadline(timeout_ms), NULL);
  grpc_slice_unref(method_slice);
  if (call == NULL) {
    if (blocking) {
      grpc_completion_queue_shutdown(cq);
      grpc_completion_queue_destroy(cq);
    }
    return make_error_status_message("failed to create gRPC call");
  }

  stream = (cspp_grpc_stream *)calloc(1, sizeof(cspp_grpc_stream));
  if (stream == NULL) {
    grpc_call_unref(call);
    if (blocking) {
      grpc_completion_queue_shutdown(cq);
      grpc_completion_queue_destroy(cq);
    }
    return make_error_status_message("out of memory");
  }
  init_grpc_stream(stream, call, cq, NULL, CSPP_GRPC_STREAM_SIDE_CLIENT, shape, blocking);
  stream->shared_cq = !blocking;

  if (!scheme_metadata_to_grpc(metadata_ls, &stream->send_metadata, &stream->send_metadata_count,
                               &metadata_error)) {
    cleanup_grpc_stream(stream);
    return make_error_status_message(metadata_error);
  }

  memset(ops, 0, sizeof(ops));
  ops[nops].op = GRPC_OP_SEND_INITIAL_METADATA;
  ops[nops].data.send_initial_metadata.count = stream->send_metadata_count;
  ops[nops].data.send_initial_metadata.metadata = stream->send_metadata;
  nops += 1;
  if (shape == CSPP_GRPC_STREAM_SHAPE_SERVER) {
    if (payload != Sfalse) {
      send_message = make_request_buffer(payload, start, stop);
      stream->pending_send_message = send_message;
      ops[nops].op = GRPC_OP_SEND_MESSAGE;
      ops[nops].data.send_message.send_message = send_message;
      nops += 1;
    }
    ops[nops].op = GRPC_OP_SEND_CLOSE_FROM_CLIENT;
    nops += 1;
  }

  err = grpc_call_start_batch(call, ops, nops, &stream->send_tag, NULL);
  if (err != GRPC_CALL_OK) {
    cleanup_grpc_stream(stream);
    return make_call_error_status(err);
  }
  if (!blocking) stream->open_pending = 1;
  if (blocking) {
    ptr ans = wait_stream_complete(stream, &stream->send_tag,
                                   "unexpected gRPC stream open event");
    if (ans != Strue) return ans;
    if (stream->pending_send_message != NULL) {
      grpc_byte_buffer_destroy(stream->pending_send_message);
      stream->pending_send_message = NULL;
    }
    stream->send_started = 1;
    if (shape == CSPP_GRPC_STREAM_SHAPE_SERVER) stream->send_closed = 1;
  }
  return make_handle((uptr)stream);
}

ptr cspp_net_grpc_stream_open(uptr handle, const char *method, int shape, ptr payload, int start,
                                int stop, ptr metadata_ls, int timeout_ms) {
  return start_grpc_stream(handle, method, shape, payload, start, stop, metadata_ls,
                           timeout_ms, 1);
}

ptr cspp_net_grpc_stream_open_start(uptr handle, const char *method, int shape, ptr payload,
                                      int start, int stop, ptr metadata_ls, int timeout_ms) {
  return start_grpc_stream(handle, method, shape, payload, start, stop, metadata_ls,
                           timeout_ms, 0);
}

ptr cspp_net_grpc_stream_open_poll(uptr handle) {
  cspp_grpc_stream *stream = (cspp_grpc_stream *)handle;
  int success = 0;
  if (stream == NULL || stream->closed)
    return make_error_status_message("invalid gRPC stream handle");
  if (!grpc_take_completed_tag(&stream->send_tag, &success)) return Sfalse;
  stream->open_pending = 0;
  if (stream->pending_send_message != NULL) {
    grpc_byte_buffer_destroy(stream->pending_send_message);
    stream->pending_send_message = NULL;
  }
  if (!success) return make_error_status_message("gRPC stream open failed");
  stream->send_started = 1;
  if (stream->shape == CSPP_GRPC_STREAM_SHAPE_SERVER) stream->send_closed = 1;
  return Strue;
}

ptr cspp_net_grpc_stream_send(uptr handle, ptr payload, int start, int stop) {
  return stream_send_message((cspp_grpc_stream *)handle, payload, start, stop);
}

ptr cspp_net_grpc_stream_recv(uptr handle) {
  cspp_grpc_stream *stream = (cspp_grpc_stream *)handle;
  grpc_op ops[2];
  grpc_call_error err;
  size_t nops = 0;
  ptr payload;

  if (stream == NULL || stream->call == NULL) return make_error_status_message("invalid gRPC stream");
  if (stream->closed) return make_error_status_message("gRPC stream is closed");
  if (stream->recv_closed) {
    if (stream->side == CSPP_GRPC_STREAM_SIDE_CLIENT) {
      ptr status = receive_stream_status(stream);
      if (status != Strue) return status;
    }
    return Seof_object;
  }

  if (!stream->recv_pending) {
    memset(ops, 0, sizeof(ops));
    if (stream->side == CSPP_GRPC_STREAM_SIDE_CLIENT && !stream->recv_initial_done) {
      ops[nops].op = GRPC_OP_RECV_INITIAL_METADATA;
      ops[nops].data.recv_initial_metadata.recv_initial_metadata = &stream->recv_initial_metadata;
      nops += 1;
    }
    ops[nops].op = GRPC_OP_RECV_MESSAGE;
    ops[nops].data.recv_message.recv_message = &stream->pending_recv_message;
    nops += 1;
    err = grpc_call_start_batch(stream->call, ops, nops, &stream->recv_tag, NULL);
    if (err != GRPC_CALL_OK) return make_call_error_status(err);
    stream->recv_pending = 1;
    if (stream->shared_cq) return make_would_block_status();
  }
  if (stream->shared_cq) {
    int success = 0;
    if (!grpc_take_completed_tag(&stream->recv_tag, &success))
      return make_would_block_status();
    stream->recv_pending = 0;
    if (!success) return make_error_status_message("gRPC stream receive failed");
  } else {
    ptr ans = wait_stream_complete(stream, &stream->recv_tag,
                                   "unexpected gRPC stream receive event");
    if (ans != Strue) return ans;
    stream->recv_pending = 0;
  }
  if (stream->side == CSPP_GRPC_STREAM_SIDE_CLIENT) stream->recv_initial_done = 1;

  if (stream->pending_recv_message != NULL) {
    payload = maybe_bytevector_from_buffer(stream->pending_recv_message);
    grpc_byte_buffer_destroy(stream->pending_recv_message);
    stream->pending_recv_message = NULL;
    return payload;
  }

  stream->recv_closed = 1;
  if (stream->side == CSPP_GRPC_STREAM_SIDE_CLIENT) {
    ptr ans = receive_stream_status(stream);
    if (ans != Strue) return ans;
  }
  return Seof_object;
}

ptr cspp_net_grpc_stream_close_send(uptr handle) {
  cspp_grpc_stream *stream = (cspp_grpc_stream *)handle;
  grpc_op ops[2];
  grpc_call_error err;
  size_t nops = 0;

  if (stream == NULL || stream->call == NULL) return make_error_status_message("invalid gRPC stream");
  if (stream->closed || stream->send_closed) return Strue;

  if (stream->side == CSPP_GRPC_STREAM_SIDE_SERVER) {
    return stream_finish_server(stream, Sfalse, 0, 0, GRPC_STATUS_OK, "", Snil);
  }

  if (stream->close_send_pending) {
    int success = 0;
    if (!grpc_take_completed_tag(&stream->send_tag, &success))
      return make_would_block_status();
    stream->close_send_pending = 0;
    if (!success) return make_error_status_message("gRPC close-send failed");
    stream->send_started = 1;
    stream->send_closed = 1;
    return Strue;
  }

  memset(ops, 0, sizeof(ops));
  if (!stream->send_started) {
    ops[nops].op = GRPC_OP_SEND_INITIAL_METADATA;
    ops[nops].data.send_initial_metadata.count = stream->send_metadata_count;
    ops[nops].data.send_initial_metadata.metadata = stream->send_metadata;
    nops += 1;
  }
  ops[nops].op = GRPC_OP_SEND_CLOSE_FROM_CLIENT;
  nops += 1;

  err = grpc_call_start_batch(stream->call, ops, nops, &stream->send_tag, NULL);
  if (err != GRPC_CALL_OK) return make_call_error_status(err);
  if (stream->shared_cq) {
    stream->close_send_pending = 1;
    return make_would_block_status();
  }
  {
    ptr ans = wait_stream_complete(stream, &stream->send_tag,
                                   "unexpected gRPC client close event");
    if (ans != Strue) return ans;
  }
  stream->send_started = 1;
  stream->send_closed = 1;
  return Strue;
}

ptr cspp_net_grpc_stream_finish(uptr handle, ptr payload, int start, int stop, int status_code,
                                  const char *status_message, ptr metadata_ls) {
  return stream_finish_server((cspp_grpc_stream *)handle, payload, start, stop, status_code,
                              status_message, metadata_ls);
}

ptr cspp_net_grpc_stream_close(uptr handle) {
  cspp_grpc_stream *stream = (cspp_grpc_stream *)handle;
  ptr ans = Strue;
  if (stream == NULL) return Strue;
  if (stream->shared_cq &&
      (stream->open_pending || stream->send_pending || stream->recv_pending ||
       stream->status_pending || stream->close_send_pending)) {
    retire_grpc_stream(stream);
    return Strue;
  }
  if (stream->side == CSPP_GRPC_STREAM_SIDE_SERVER && !stream->send_closed) {
    ans = stream_finish_server(stream, Sfalse, 0, 0, GRPC_STATUS_OK, "", Snil);
  }
  cleanup_grpc_stream(stream);
  return ans;
}

ptr cspp_net_grpc_server_request_stream(uptr handle) {
  cspp_grpc_server *server = (cspp_grpc_server *)handle;
  grpc_call *call = NULL;
  grpc_call_details details;
  grpc_metadata_array request_metadata;
  grpc_call_error err;
  grpc_event ev;
  cspp_grpc_stream *stream;
  ptr method;
  ptr metadata;

  if (server == NULL) return make_error_status_message("invalid gRPC server");

  grpc_call_details_init(&details);
  grpc_metadata_array_init(&request_metadata);

  err = grpc_server_request_call(server->server, &call, &details, &request_metadata, server->cq,
                                   server->cq, &details);
  if (err != GRPC_CALL_OK) {
    grpc_metadata_array_destroy(&request_metadata);
    grpc_call_details_destroy(&details);
    return make_call_error_status(err);
  }

  ev = grpc_completion_queue_pluck(server->cq, &details, gpr_inf_future(GPR_CLOCK_REALTIME),
                                     NULL);
  if (ev.type != GRPC_OP_COMPLETE || !ev.success) {
    if (call != NULL) grpc_call_unref(call);
    grpc_metadata_array_destroy(&request_metadata);
    grpc_call_details_destroy(&details);
    return make_error_status_message("unexpected gRPC server accept event");
  }

  stream = (cspp_grpc_stream *)calloc(1, sizeof(cspp_grpc_stream));
  if (stream == NULL) {
    if (call != NULL) grpc_call_unref(call);
    grpc_metadata_array_destroy(&request_metadata);
    grpc_call_details_destroy(&details);
    return make_error_status_message("out of memory");
  }
  init_grpc_stream(stream, call, server->cq, server, CSPP_GRPC_STREAM_SIDE_SERVER,
                   CSPP_GRPC_STREAM_SHAPE_BIDI, 0);
  stream->recv_initial_done = 1;

  method = maybe_string_from_slice(details.method);
  metadata = metadata_array_to_scheme(&request_metadata);
  grpc_metadata_array_destroy(&request_metadata);
  grpc_call_details_destroy(&details);
  return make_stream_request_vector((uptr)stream, method, metadata);
}
