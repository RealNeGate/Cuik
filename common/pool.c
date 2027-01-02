// MIT License
//
// Copyright (c) 2022 Colin Davidson
//
// Permission is hereby granted, free of charge, to any person obtaining a copy
// of this software and associated documentation files (the "Software"), to deal
// in the Software without restriction, including without limitation the rights
// to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
// copies of the Software, and to permit persons to whom the Software is
// furnished to do so, subject to the following conditions:
//
// The above copyright notice and this permission notice shall be included in all
// copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
// IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
// FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
// AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
// LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
// OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
// SOFTWARE.
//
// https://github.com/colrdavidson/workpool/blob/main/pool.h
#include "pool.h"
#include "common.h"
#include "futex.h"
#include <stdatomic.h>

#if CUIK_ALLOW_THREADS
#include <threads.h>
#endif

#ifdef CUIK_USE_SPALL_AUTO
#include "spall_native_auto.h"
#endif

#ifdef CUIK_USE_URING
#include <liburing.h>
#endif

// cross-platform thread wrappers, because microsoft couldn't be arsed to take 5 seconds and
// do this and save all the junior devs and codebases everywhere from this pile of nonsense.
#if defined(__linux__) || defined(__APPLE__)
#include <unistd.h>
#include <errno.h>
#include <linux/futex.h>
#elif defined(_WIN32)
#include <windows.h>
#include <process.h>
typedef ptrdiff_t ssize_t;
#endif

#define TPOOL_LOAD(val) atomic_load(&val)
#define TPOOL_CAS_STRONG(addr, expected, desired) atomic_compare_exchange_strong(addr, expected, desired)
#define TPOOL_CAS(addr, expected, desired) atomic_compare_exchange_weak(addr, &expected, desired)
#define TPOOL_ATOMIC_FUTEX_INC(val) (atomic_fetch_add_explicit(&val, 1, memory_order_acquire))
#define TPOOL_ATOMIC_FUTEX_DEC(val) (atomic_fetch_sub_explicit(&val, 1, memory_order_acquire))
#define __debugbreak() __builtin_debugtrap()

enum {
    POOL_IO_DEPTH = 512,
};

TPool_Thread_Local bool tpool_is_pool_thread = false;
TPool_Thread_Local bool tpool_is_io_thread = false;
TPool_Thread_Local int tpool_current_thread_idx = -1;

// static int histo[512];

#define GRAB_SUCCESS 0
#define GRAB_EMPTY   1
#define GRAB_FAILED  2

typedef struct {
    TPool_Atomic ssize_t size;
    TPool_Task *buffer;
} TPool_RingBuffer;

typedef struct {
    TPool_Atomic ssize_t top;
    TPool_Atomic ssize_t bottom;

    TPool_Atomic(TPool_RingBuffer *) ring;
} TPool_Queue;

typedef struct {
    _Alignas(64) Futex io_head;
    _Alignas(64) Futex io_tail;
    _Alignas(64) uint64_t io_head_cache;
    _Alignas(64) TPool_ReadReq entries[POOL_IO_DEPTH];
} TPool_IOQueue;

typedef struct TPool_Thread {
    thrd_t thread;
    int idx;

    TPool_Queue queue_lo;
    TPool_Queue queue_hi;
    struct TPool *pool;

    bool nested_wait;

    uint64_t last_broadcast_cnt;
    uint64_t last_broadcast;

    // A pair thread is used to submit async I/O requests to, it's
    // only created whenever that happens because I really only need
    // it for the TB linker
    bool has_pair;
    thrd_t pair_thread;

    #ifdef CUIK_USE_URING
    struct io_uring io_ring;

    _Alignas(64) _Atomic(uint64_t) io_stat_head;
    _Alignas(64) _Atomic(uint64_t) io_stat_tail;

    _Alignas(64) _Atomic(uint64_t) used_entries[POOL_IO_DEPTH / 64];
    _Alignas(64) TPool_ReadReq entries[POOL_IO_DEPTH];
    #else
    TPool_IOQueue* io_submit;
    #endif

    size_t stats_requested_size;
    size_t stats_requests;

    int inside_io;
    _Atomic int io_pressure;

    uint64_t last_submit_t;
    tpool_task_proc* last_run;
} TPool_Thread;

TPool_RingBuffer *tpool_ring_make(ssize_t size) {
    TPool_RingBuffer *ring = cuik_malloc(sizeof(TPool_RingBuffer));
    ring->size = size;
    ring->buffer = cuik_calloc(ring->size, sizeof(TPool_Task));
    return ring;
}

TPool_Queue tpool_queue_make(ssize_t size) {
    TPool_Queue d = {};
    TPool_RingBuffer *ring = tpool_ring_make(size);
    atomic_store(&d.ring, ring);
    return d;
}

void tpool_queue_delete(TPool_Queue *q) {
    cuik_free(q->ring->buffer);
    cuik_free(q->ring);
}

TPool_RingBuffer *tpool_ring_grow(TPool_RingBuffer *ring, ssize_t bottom, ssize_t top) {
    TPool_RingBuffer *new_ring = tpool_ring_make(ring->size * 2);
    for (ssize_t i = top; i < bottom; i++) {
        new_ring->buffer[i % new_ring->size] = ring->buffer[i % ring->size];
    }
    return new_ring;
}

void _thread_init(TPool *pool, TPool_Thread *thread, int idx) {
    thread->queue_lo = tpool_queue_make(64);
    thread->queue_hi = tpool_queue_make(64);
    thread->pool = pool;
    thread->idx = idx;
}

uint64_t cuik_time_in_nanos(void);
void cuikperf_region_start(const char* fmt, const char* extra);
void cuikperf_region_end(void);

void _tpool_queue_push(TPool *pool, TPool_Queue *queue, tpool_task_proc* fn, int val_count, void** val) {
    assert(val_count <= 3);
    ssize_t bot                = atomic_load_explicit(&queue->bottom, memory_order_relaxed);
    ssize_t top                = atomic_load_explicit(&queue->top,    memory_order_acquire);
    TPool_RingBuffer *cur_ring = atomic_load_explicit(&queue->ring,   memory_order_relaxed);

    ssize_t size = bot - top;
    if (size > (cur_ring->size - 1)) {
        // Queue is full
        char buf[32];
        snprintf(buf, 32, "%zu", size);
        cuikperf_region_start("resize", buf);
        queue->ring = tpool_ring_grow(queue->ring, bot, top);
        cur_ring = atomic_load_explicit(&queue->ring, memory_order_relaxed);
        cuikperf_region_end();
    }

    cur_ring->buffer[bot % cur_ring->size].do_work = fn;
    memcpy(&cur_ring->buffer[bot % cur_ring->size].args, val, val_count * sizeof(void*));

    atomic_thread_fence(memory_order_release);
    TPOOL_ATOMIC_FUTEX_INC(pool->tasks_tail);
    atomic_store_explicit(&queue->bottom, bot + 1, memory_order_relaxed);

    // Only broadcast if there's sleepers, this is probably not the best way to handle ngl
    if (pool->sleeping_tasks) {
        cuikperf_region_start("BROADCAST", NULL);
        futex_broadcast(&pool->tasks_tail);
        cuikperf_region_end();
    }
}

static int _tpool_queue_take(TPool_Queue *queue, TPool_Task *task) {
    ssize_t bot = atomic_load_explicit(&queue->bottom, memory_order_relaxed) - 1;
    TPool_RingBuffer *cur_ring = atomic_load_explicit(&queue->ring, memory_order_relaxed);
    atomic_store_explicit(&queue->bottom, bot, memory_order_relaxed);
    atomic_thread_fence(memory_order_seq_cst);

    ssize_t top = atomic_load_explicit(&queue->top, memory_order_relaxed);
    if (top <= bot) {
        // Queue is not empty
        *task = cur_ring->buffer[bot % cur_ring->size];
        if (top == bot) {
            // Only one entry left in queue
            if (!atomic_compare_exchange_strong_explicit(&queue->top, &top, top + 1, memory_order_seq_cst, memory_order_relaxed)) {
                // Race failed
                atomic_store_explicit(&queue->bottom, bot + 1, memory_order_relaxed);
                return GRAB_EMPTY;
            }

            atomic_store_explicit(&queue->bottom, bot + 1, memory_order_relaxed);
            return GRAB_SUCCESS;
        }

        // We got a task without hitting a race
        return GRAB_SUCCESS;
    } else {
        // Queue is empty
        atomic_store_explicit(&queue->bottom, bot + 1, memory_order_relaxed);
        return GRAB_EMPTY;
    }
}

static int _tpool_queue_steal(TPool_Queue *queue, TPool_Task *task) {
    ssize_t top = atomic_load_explicit(&queue->top, memory_order_acquire);
    atomic_thread_fence(memory_order_seq_cst);
    ssize_t bot = atomic_load_explicit(&queue->bottom, memory_order_acquire);

    int ret = GRAB_EMPTY;
    if (top < bot) {
        // Queue is not empty
        TPool_RingBuffer *cur_ring = atomic_load_explicit(&queue->ring, memory_order_consume);
        *task = cur_ring->buffer[top % cur_ring->size];

        if (!atomic_compare_exchange_strong_explicit(&queue->top, &top, top + 1, memory_order_seq_cst, memory_order_relaxed)) {
            // Race failed
            ret = GRAB_FAILED;
        } else {
            ret = GRAB_SUCCESS;
        }
    }
    return ret;
}

void cuikperf_thread_start(void);
void cuikperf_thread_stop(void);
void cuikperf_region_start(const char* label, const char* extra);
void cuikperf_region_end(void);

// Receive I/O jobs, generate new tasks
static _Thread_local bool io_waits_in_use;
static _Thread_local struct futex_waitv io_waits[2];

bool tpool_process_cqes(TPool* pool, TPool_Thread* thread, int wait_res) {
    #ifdef CUIK_USE_URING
    struct io_uring* ring = &thread->io_ring;
    struct io_uring_cqe* cqe;
    if (wait_res == -4) {
        return false;
    } else if (wait_res == -ETIME || wait_res == -EAGAIN) {
        // if we timeout, we'll just process CQEs unless there is none
        return false;
    }

    char buf[32];
    snprintf(buf, 32, "%d, %d", io_uring_sq_ready(&thread->io_ring), io_uring_cq_ready(&thread->io_ring));
    cuikperf_region_start("I/O", buf);
    if (wait_res < 0) {
        printf("error: io_uring_wait_cqe!");
        abort();
    }

    bool result = false;

    bool more;
    size_t nr, n;
    TPool_ReadReq reqs[64];
    do {
        n = 0, nr = 0;
        more = false;

        // Unpack requests
        unsigned int head;
        io_uring_for_each_cqe(ring, head, cqe) {
            if (n >= 64) {
                more = true;
                break;
            }

            nr += io_uring_cqe_nr(cqe);

            void* data = io_uring_cqe_get_data(cqe);
            if (data == &io_waits) {
                io_waits_in_use = false;
                continue;
            }

            if (cqe->res < 0) {
                printf("error: io_uring_wait_cqe! %s\n", strerror(-cqe->res));
                abort();
            }

            // completions come in out of order, so we track a bitmap
            // rather than a queue like the pread impl.
            TPool_ReadReq* src = data;
            TPool_ReadReq* req = &reqs[n++];
            size_t req_i = src - thread->entries;
            assert(req_i < POOL_IO_DEPTH);
            memcpy(req, src, sizeof(TPool_ReadReq));

            // free up slot now
            thread->used_entries[req_i / 64] &= ~(1ull << (req_i % 64));

            thread->stats_requested_size += req->size;
            thread->stats_requests += 1;
            // printf("  COMP %d %zu %zu %zu\n", req->fd, req->offset, req->size, req_i);
        }

        if (nr > 0) {
            // Advance
            io_uring_cq_advance(ring, nr);
            thread->io_pressure -= n;
            result = true;

            // Follow through on callbacks
            thread->inside_io++;
            FOR_N(i, 0, n) {
                reqs[i].do_work(pool, &reqs[i]);
                thread->io_stat_head++;
            }
            thread->inside_io--;
        }
    } while (more);

    cuikperf_region_end();
    return result;
    #endif
}

bool tpool_is_in_io(TPool *pool) {
    assert(tpool_is_pool_thread);
    TPool_Thread *current_thread = &pool->threads[tpool_current_thread_idx];
    return current_thread->inside_io > 1;
}

static size_t estimate_io_load(TPool_Thread* current_thread) {
    #ifdef CUIK_USE_URING
    return current_thread->io_stat_tail - current_thread->io_stat_head;
    #else
    return current_thread->io_pressure;
    #endif
}

static void try_submit_io(TPool* pool, TPool_Thread* thread, bool force) {
    #if CUIK_USE_URING
    if (thread->has_pair) {
        uint64_t t = cuik_time_in_nanos();
        uint64_t elapsed = t - thread->last_submit_t;

        int z = io_uring_sq_ready(&thread->io_ring);
        if ((z > 128 && elapsed > 300000) || (z > 192)) {
            force = true;
        }

        if (force && z > 0) {
            char buf[16];
            snprintf(buf, 16, "%d", z);
            cuikperf_region_start("try_uring_submit", buf);

            io_uring_submit(&thread->io_ring);

            if (thread->inside_io < 1) {
                struct io_uring_cqe* cqe;
                int ret = io_uring_peek_cqe(&thread->io_ring, &cqe);
                tpool_process_cqes(pool, thread, ret);
            }

            thread->last_submit_t = t;
            cuikperf_region_end();
        }
    }
    #endif
}

void tpool_io_sync(TPool* pool) {
    assert(tpool_is_pool_thread);
    TPool_Thread* thread = &pool->threads[tpool_current_thread_idx];

    #if CUIK_USE_URING
    if (thread->has_pair) {
        uint64_t t = cuik_time_in_nanos();
        uint64_t elapsed = t - thread->last_submit_t;

        int z = io_uring_sq_ready(&thread->io_ring);
        if (z > 0) {
            char buf[32];
            snprintf(buf, 32, "%d, %d", z, io_uring_cq_ready(&thread->io_ring));
            cuikperf_region_start("force_uring_submit", buf);

            int ret = io_uring_submit_and_wait(&thread->io_ring, 1);
            tpool_process_cqes(pool, thread, ret);

            thread->last_submit_t = t;
            cuikperf_region_end();
        } else {
            struct io_uring_cqe* cqe;
            int ret = io_uring_peek_cqe(&thread->io_ring, &cqe);
            tpool_process_cqes(pool, thread, ret);
        }
    }
    #endif
}

bool tpool_is_high_io_load(TPool* pool) {
    TPool_Thread* thread = &pool->threads[tpool_current_thread_idx];
    uint64_t est = estimate_io_load(thread);
    return est > (POOL_IO_DEPTH * 1) / 6;
}

static bool get_task(TPool* pool, TPool_Thread* current_thread, TPool_Task* task, bool hi) {
    if (_tpool_queue_take(hi ? &current_thread->queue_hi : &current_thread->queue_lo, task) == GRAB_SUCCESS) {
        return true;
    }

    int idx = current_thread->idx;
    for (int i = 1; i < pool->thread_count; i++) {
        idx = (idx + 1) % pool->thread_count;
        TPool_Thread *thread = &pool->threads[idx];

        int res = _tpool_queue_steal(hi ? &thread->queue_hi : &thread->queue_lo, task);
        if (res == GRAB_SUCCESS) { return true; }
    }

    return false;
}

static void invoke_task(TPool* pool, TPool_Thread* current_thread, TPool_Task* task) {
    pool->tasks_pre_tail++;
    task->do_work(pool, task->args);

    uint64_t now = cuik_time_in_nanos();
    current_thread->last_broadcast_cnt++;
    if (now - current_thread->last_broadcast > 100000) {
        atomic_fetch_add(&pool->tasks_head, current_thread->last_broadcast_cnt);
        futex_broadcast(&pool->tasks_head);

        current_thread->last_broadcast = now;
        current_thread->last_broadcast_cnt = 0;
    }
}

static void issue_load(TPool* pool, TPool_Thread* current_thread, bool main_thread, Futex* my_done, Futex* my_count) {
    if (!pool->running) {
        return;
    }

    #ifdef CUIK_USE_URING
    struct io_uring_cqe* cqe;
    #endif

    TPool_Task task;
    enum { BASE_OVERLOAD = 32 };

    uint64_t sq_overload = BASE_OVERLOAD; // (POOL_IO_DEPTH * 2) / 3;
    uint64_t cq_overload = BASE_OVERLOAD;

    int64_t tasks_head, old_tail;
    int64_t tasks_tail = TPOOL_LOAD(pool->tasks_tail);

    // Fill and drain cycles
    cuikperf_region_start("Work", NULL);
    bool retry;
    do {
        retry = false;
        old_tail = tasks_tail;

        if (current_thread->has_pair) {
            // Try to submit 64 SQEs in a batch
            char buf[32];
            snprintf(buf, 32, "%d, %d", io_uring_sq_ready(&current_thread->io_ring), io_uring_cq_ready(&current_thread->io_ring));
            if (io_uring_sq_ready(&current_thread->io_ring) < sq_overload) {
                cuikperf_region_start("SQ fill", buf);
                while (io_uring_sq_ready(&current_thread->io_ring) < sq_overload &&
                       get_task(pool, current_thread, &task, false)) {
                    invoke_task(pool, current_thread, &task);
                    retry = true;
                }
                cuikperf_region_end();
            }

            try_submit_io(pool, current_thread, true);

            // Run tasks that don't add I/O until we've drained CQEs.
            snprintf(buf, 32, "%d, %d", io_uring_sq_ready(&current_thread->io_ring), io_uring_cq_ready(&current_thread->io_ring));
            if (io_uring_cq_ready(&current_thread->io_ring) < cq_overload) {
                cuikperf_region_start("CQ drain", buf);

                while (io_uring_cq_ready(&current_thread->io_ring) < cq_overload &&
                       get_task(pool, current_thread, &task, true)) {
                    invoke_task(pool, current_thread, &task);
                    retry = true;
                }
                cuikperf_region_end();
            }

            int ret = io_uring_peek_cqe(&current_thread->io_ring, &cqe);
            tpool_process_cqes(pool, current_thread, ret);

            int sqes = io_uring_sq_ready(&current_thread->io_ring);
            cq_overload = sqes < BASE_OVERLOAD ? sqes : BASE_OVERLOAD;
        } else {
            while (!current_thread->has_pair && get_task(pool, current_thread, &task, false)) {
                invoke_task(pool, current_thread, &task);
                retry = true;
            }

            while (!current_thread->has_pair && get_task(pool, current_thread, &task, true)) {
                invoke_task(pool, current_thread, &task);
                retry = true;
            }
        }

        tasks_tail = TPOOL_LOAD(pool->tasks_tail);
    } while (retry || old_tail != tasks_tail);
    cuikperf_region_end();

    uint64_t now = cuik_time_in_nanos();

    if (current_thread->last_broadcast_cnt > 0) {
        tasks_head = atomic_fetch_add(&pool->tasks_head, current_thread->last_broadcast_cnt) + current_thread->last_broadcast_cnt;
        current_thread->last_broadcast = now;
        current_thread->last_broadcast_cnt = 0;
        // printf("%d: SIG? %ld %ld\n", tpool_current_thread_idx, tasks_head, tasks_tail);
    } else {
        tasks_head = TPOOL_LOAD(pool->tasks_head);
    }

    if (tasks_head == tasks_tail) {
        cuikperf_region_start("Broadcast", NULL);
        futex_broadcast(&pool->tasks_head);
        cuikperf_region_end();
    }

    bool can_sleep;
    bool timeout = false;
    if (my_done && my_count) {
        // Can only sleep if there's no more work to be done
        can_sleep = *my_done == *my_count;
    } else {
        // Can sleep if the only work is already being done.
        can_sleep = pool->tasks_pre_tail == tasks_tail;
        timeout = true;
    }

    if (current_thread->has_pair && can_sleep) {
        pool->sleeping_tasks |= 1ull << (tpool_current_thread_idx % 64ull);

        // We've run out of work, we're now waiting for more tasks or I/O.
        // So we enqueue a futex_wait onto the io_uring and wait for that.
        struct io_uring_sqe *sqe = NULL;
        if (!io_waits_in_use && pool->thread_count > 1) {
            sqe = io_uring_get_sqe(&current_thread->io_ring);
            if (sqe != NULL) {
                io_waits_in_use = true;

                // Wait for head AND tail
                io_waits[0] = (struct futex_waitv){ tasks_tail, (uint64_t) &pool->tasks_tail, FUTEX2_SIZE_U32 | FUTEX2_PRIVATE };
                io_waits[1] = (struct futex_waitv){ tasks_head, (uint64_t) &pool->tasks_head, FUTEX2_SIZE_U32 | FUTEX2_PRIVATE };
                io_uring_prep_futex_waitv(sqe, io_waits, 2, 0);
                io_uring_sqe_set_data(sqe, io_waits);
            }
        }

        // printf("%d: WAIT! %ld %ld %u %u\n", tpool_current_thread_idx, tasks_head, tasks_tail, io_uring_sq_ready(&current_thread->io_ring), io_uring_cq_ready(&current_thread->io_ring));

        char buf[32];
        snprintf(buf, 32, "%p", sqe);
        cuikperf_region_start("Wait", buf);

        int ret;
        if (timeout) {
            struct __kernel_timespec ts;
            ts.tv_sec  = 0;
            ts.tv_nsec = 500000;
            ret = io_uring_wait_cqes(&current_thread->io_ring, &cqe, 1, &ts, NULL);
            // ret = io_uring_submit_and_wait(&current_thread->io_ring, 1);
        } else {
            ret = io_uring_submit_and_wait(&current_thread->io_ring, 1);
        }

        cuikperf_region_end();
        tpool_process_cqes(pool, current_thread, ret);
        pool->sleeping_tasks &= ~(1ull << (tpool_current_thread_idx % 64ull));
    }
}

int _tpool_worker(void *ptr) {
    TPool_Task task;
    TPool_Thread *current_thread = (TPool_Thread *)ptr;
    tpool_current_thread_idx = current_thread->idx;
    tpool_is_pool_thread = true;
    TPool *pool = current_thread->pool;

    cuikperf_thread_start();

    #ifdef CUIK_USE_SPALL_AUTO
    spall_auto_thread_init(tpool_current_thread_idx, SPALL_DEFAULT_BUFFER_SIZE);
    #endif

    cuikperf_region_start("Worker", NULL);
    while (pool->running) {
        issue_load(pool, current_thread, false, NULL, NULL);
    }
    cuikperf_region_end();

    #ifdef CUIK_USE_SPALL_AUTO
    spall_auto_thread_quit();
    #endif

    cuikperf_thread_stop();
    return 0;
}

static void tpool_init_io(TPool* pool, TPool_Thread* thread) {
    // lazy init of I/O thread
    if (!thread->has_pair) {
        thread->has_pair = true;

        #ifdef CUIK_USE_URING
        int ret = io_uring_queue_init(POOL_IO_DEPTH, &thread->io_ring, IORING_FEAT_NODROP);
        assert(ret == 0);
        #else
        thread->io_submit = cuik_aligned_alloc(sizeof(TPool_IOQueue), alignof(TPool_IOQueue));
        memset(thread->io_submit, 0, sizeof(TPool_IOQueue));
        #endif
    }
}

void tpool_io_prep(TPool* pool) {
    assert(tpool_is_pool_thread);
    tpool_init_io(pool, &pool->threads[tpool_current_thread_idx]);
}

void tpool_io_read_flush(TPool* pool) {
    tpool_io_prep(pool);
    TPool_Thread* thread = &pool->threads[tpool_current_thread_idx];
    try_submit_io(pool, thread, false);
}

void tpool_io_read(TPool* pool, int fd, size_t offset, size_t size, void* data, tpool_io_task_proc* fn, void* arg0, void* arg1, void* arg2, bool batch) {
    tpool_io_prep(pool);

    assert((offset & 511) == 0);
    assert((size   & 511) == 0);

    TPool_Thread* thread = &pool->threads[tpool_current_thread_idx];
    const uint64_t top_bit = 1ull << 63ull;

    #ifdef CUIK_USE_URING
    struct io_uring* ring = &thread->io_ring;

    size_t i = 0;
    uint64_t curr = thread->used_entries[0];
    for (;;) {
        // Check the other bit words, if we run out then wait for io_uring
        bool b = false;
        while (curr == UINT64_MAX) {
            i++;
            if (i == POOL_IO_DEPTH / 64) {
                if (!b) cuikperf_region_start("slot_pressure", NULL);
                int ret = io_uring_submit_and_wait(ring, 1);
                tpool_process_cqes(pool, thread, ret);
                i = 0;
                b = true;
            }

            curr = thread->used_entries[i];
        }

        if (b) {
            cuikperf_region_end();
        }

        uint64_t free_i = __builtin_ffsll(~curr) - 1;
        uint64_t next   = curr | (1ull << free_i);
        if (atomic_compare_exchange_strong(&thread->used_entries[i], &curr, next)) {
            thread->io_pressure++;

            struct io_uring_sqe* sqe = io_uring_get_sqe(ring);
            while (sqe == NULL) {
                cuikperf_region_start("sqe_pressure", NULL);
                int ret = io_uring_submit_and_wait(ring, 1);
                tpool_process_cqes(pool, thread, ret);
                sqe = io_uring_get_sqe(ring);
                cuikperf_region_end();
            }

            assert(free_i < 64);
            free_i += i*64;

            // printf("  READ %d %zu %zu %zu\n", fd, offset, size, free_i);
            thread->entries[free_i] = (TPool_ReadReq){ fd, offset, size, data, fn, { arg0, arg1, arg2 } };
            atomic_thread_fence(memory_order_release);

            // int r = madvise(data, size, MADV_POPULATE_READ);
            // assert(r == 0);

            // io_uring_prep_madvise(sqe, data, size, MADV_POPULATE_READ);
            io_uring_prep_read(sqe, fd, data, size, offset);
            io_uring_sqe_set_data(sqe, &thread->entries[free_i]);
            thread->io_stat_tail++;

            if (!batch) {
                try_submit_io(pool, thread, false);
            }

            // printf("  READ %d:%zx:%zd (%p %zu)\n", fd, offset / 4096, size / 4096, sqe, free_i);
            break;
        }
    }
    #else
    TPool_IOQueue* queue = thread->io_submit;
    uint64_t t = queue->io_tail;
    uint64_t next_t = (t & ~top_bit) + 1;

    // wait for the queue to empty up
    uint64_t h;
    while (h = queue->io_head_cache, next_t - h > POOL_IO_DEPTH - 1) {
        // refresh cache
        h = queue->io_head_cache = queue->io_head;

        if (next_t - h > POOL_IO_DEPTH - 1) {
            cuikperf_region_start("pressure", NULL);
            futex_wait(&queue->io_head, h);
            h = queue->io_head_cache = queue->io_head;
            cuikperf_region_end();
        }
    }

    queue->entries[t % POOL_IO_DEPTH] = (TPool_ReadReq){ fd, offset, size, data, fn, { arg0, arg1, arg2 } };
    atomic_thread_fence(memory_order_release);
    // since we're only incrementing this will preserve the sleep bit, given
    // we don't add 9 quintillion I/O requests I guess?
    atomic_fetch_add(&queue->io_tail, 1);
    // only signal the futex if the I/O thread is sleeping
    if (t & top_bit) {
        cuikperf_region_start("signal", NULL);
        futex_signal(&queue->io_tail);
        cuikperf_region_end();
    }
    #endif
}

void tpool_add_task(TPool *pool, bool hi_prio, tpool_task_proc* fn, void* val) {
    assert(tpool_is_pool_thread);
    TPool_Thread *current_thread = &pool->threads[tpool_current_thread_idx];
    TPool_Queue* queue = hi_prio ? &current_thread->queue_hi : &current_thread->queue_lo;
    _tpool_queue_push(pool, queue, fn, 1, &val);
}

void tpool_add_task2(TPool *pool, bool hi_prio, tpool_task_proc* fn, int arg_count, void** args) {
    assert(tpool_is_pool_thread);
    TPool_Thread *current_thread = &pool->threads[tpool_current_thread_idx];
    TPool_Queue* queue = hi_prio ? &current_thread->queue_hi : &current_thread->queue_lo;
    _tpool_queue_push(pool, queue, fn, arg_count, args);
}

void tpool_io_forward(TPool *pool, bool hi_prio, tpool_task_proc* fn, int arg_count, void** args) {
    assert(0);
}

void tpool_wait_for_jobs(TPool *pool, Futex* done, Futex* count) {
    TPool_Thread* thread = &pool->threads[tpool_current_thread_idx];
    while (pool->running && *done != *count) {
        issue_load(pool, thread, true, done, count);
    }
}

void tpool_wait_for_jobs2(TPool *pool, Futex* done, int64_t count) {
    TPool_Thread* thread = &pool->threads[tpool_current_thread_idx];
    Futex count2 = count;

    while (pool->running && *done != count) {
        issue_load(pool, thread, true, done, &count2);
    }
}

int tpool_num_threads(TPool *pool) {
    return pool->thread_count;
}

void tpool_init(TPool *pool, int child_thread_count) {
    cuikperf_region_start("tpool_init", NULL);

    int thread_count = child_thread_count + 1;
    *pool = (TPool){ 0 };
    pool->thread_count = thread_count;
    pool->threads = cuik_calloc(pool->thread_count, sizeof(TPool_Thread));
    pool->running = true;

    // setup the main thread
    _thread_init(pool, &pool->threads[0], 0);
    tpool_current_thread_idx = 0;
    tpool_is_pool_thread = true;

    for (int i = 1; i < pool->thread_count; i++) {
        _thread_init(pool, &pool->threads[i], i);
        thrd_create(&pool->threads[i].thread, _tpool_worker, &pool->threads[i]);
    }
    cuikperf_region_end();
}

void tpool_io_prep_all(TPool *pool) {
}

void tpool_destroy(TPool *pool) {
    cuikperf_region_start("tpool_destroy", NULL);

    pool->running = false;
    for (int i = 0; i < pool->thread_count; i++) {
        #ifndef CUIK_USE_URING
        if (pool->threads[i].has_pair) {
            pool->threads[i].io_submit->io_tail = -1;
            futex_signal(&pool->threads[i].io_submit->io_tail);
        }
        #endif
    }
    for (int i = 1; i < pool->thread_count; i++) {
        pool->tasks_tail++;
        futex_broadcast(&pool->tasks_tail);
        thrd_join(pool->threads[i].thread, NULL);
    }
    for (int i = 0; i < pool->thread_count; i++) {
        tpool_queue_delete(&pool->threads[i].queue_lo);
        printf("STATS %.3f MiB | %zu\n", pool->threads[i].stats_requested_size / (1024.0f * 1024.0f), pool->threads[i].stats_requests);
    }

    cuik_free(pool->threads);
    cuikperf_region_end();
}
