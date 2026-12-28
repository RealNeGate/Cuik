// Each worker thread is given a paired I/O thread which just waits
// for io_uring or other async I/O completion, the reason for it being
// a separate paired thread is because it means each queue can submit
// in parallel and I/O tasks can finish without needing to wait for the
// current task to end.
#include "linker.h"
#include <hashes.h>
#include <file_map.h>
#include "../tb/objects/parse_prelude.h"

#if __STDC_VERSION__ < 201112L || defined(__STDC_NO_ATOMICS__)
#error "Missing C11 support for stdatomic.h"
#endif

#include <stdatomic.h>
// #include "xxhash.h"

static int histo1[1000];
static int histo2[1000];

#define JOB_READ(next, offset, size, buffer) if (job->state = (next), !tb_linker_job_read_FAST(l, job, offset, size, (void**) buffer)) { return false; }

uint64_t xxh_64(const void *key, size_t len, uint64_t h) {
    // primes used in mul-rot updates
    uint64_t p1 = 0x9e3779b185ebca87, p2 = 0xc2b2ae3d27d4eb4f,
    p3 = 0x165667b19e3779f9, p4 =0x85ebca77c2b2ae63, p5 = 0x27d4eb2f165667c5;

    // inital 32-byte (4x8) wide hash state
    uint64_t s[4] = {h+p1+p2, h+p2, h, h-p1};

    // bulk work: process all 32 byte blocks
    uint64_t *k32 = (uint64_t*) key;
    for (int i=0; i < (len/32); i++) {
        uint64_t b[4] = {k32[4*i+0], k32[4*i+1], k32[4*i+2], k32[4*i+3]};
        for (int j=0;j<4;j++) b[j] = b[j]*p2+s[j];
        for (int j=0;j<4;j++) s[j] = ((b[j] << 31) | (b[j] >> 33))*p1;
    }

    // mix 32-byte state down to 8-byte state, initalize to value for short keys
    uint64_t s64 = (s[2] + p5);
    if (len >= 32) {
        s64  = ((s[0] << 1)  | (s[0] >> 63)) + ((s[1] << 7)  | (s[1] >> 57)) +
            ((s[2] << 12) | (s[2] >> 52)) + ((s[3] << 18) | (s[3] >> 46));
        for (int i=0; i<4;i++) {
            uint64_t ps = (((s[i]*p2) << 31) | ((s[i]*p2) >> 33))*p1;
            s64 = (s64 ^ ps)*p1 + p4;
        }
    }
    s64 += len;

    // up to 31 bytes remain, process 0-3 8 byte blocks
    uint8_t *tail = (uint8_t *) (key + (len/32)*32);
    for (int i=0;i < (len & 31) / 8; i++,tail+=8) {
        uint64_t b = (*((uint64_t*) tail))*p2;
        b = (((b << 31)| (b >> 33))*p1) ^ s64;
        s64 = ((b << 27) | (b >> 37))*p1 + p4;
    }

    // up to 7 bytes remain, process 0-1 4 byte block
    for (int i=0;i< (len & 7) / 4; i++, tail +=4) {
        uint64_t b = s64 ^ (*(uint32_t*)tail)*p1;
        s64 = ((b << 23) | (b >> 41))*p2 + p3;
    }

    // up to 3 bytes remain, process 0-3 1 byte blocks
    for (int i=0;i<(len & 3); i++,tail++) {
        uint64_t b = s64 ^ (*tail)*p5;
        s64 = ((b << 11) | (b >> 53))*p1;
    }

    // finalization mix
    s64 =  (s64 ^ (s64 >> 33))*p2;
    s64 =  (s64 ^ (s64 >> 29))*p3;
    return (s64 ^ (s64 >> 32));
}

static uint32_t namehs_hash(const void* a) {
    const TB_Slice* sym = a;
    return tb__murmur3_32(sym->data, sym->length);
}

static bool namehs_cmp(const void* a, const void* b) {
    const TB_Slice* aa = a;
    const TB_Slice* bb = b;
    return aa->length == bb->length && memcmp(aa->data, bb->data, aa->length) == 0;
}

static uint32_t symhs_hash(const void* a) {
    const TB_Slice* sym = a;
    // histo1[sym->length > 999 ? 999 : sym->length] += 1;
    uint32_t h = tb__murmur3_32(sym->data, sym->length);
    // uint64_t h = xxh_64(sym->data, sym->length, 0);
    return h;
}

static bool symhs_cmp(const void* a, const void* b) {
    const TB_Slice* aa = a;
    const TB_Slice* bb = b;
    return aa->length == bb->length && memcmp(aa->data, bb->data, aa->length) == 0;
}

static uint32_t objhs_hash(const void* a) {
    const TB_LinkerObject* obj = a;

    uint32_t h = 0;
    h = tb__murmur3_mix(h, obj->file->fd);
    h = tb__murmur3_mix(h, obj->offset);
    return tb__murmur3_finalize(h, 8);
}

static bool objhs_cmp(const void* a, const void* b) {
    const TB_LinkerObject* aa = a;
    const TB_LinkerObject* bb = b;
    return aa->file == bb->file && aa->offset == bb->offset;
}

static uint32_t strhs_hash(const void* a) {
    uint32_t h = 0x811C9DC5;
    const char* str = a;
    while (*str) {
        h = ((uint8_t) *str++ ^ h) * 0x01000193;
    }
    return h;
}

static bool strhs_cmp(const void* a, const void* b) {
    return strcmp(a, b) == 0;
}

#define NBHM_IS_SET
#define NBHM_FN(n) strhs_ ## n
#include <nbhm.h>

#define NBHM_IS_SET
#define NBHM_FN(n) namehs_ ## n
#include <nbhm.h>

#define NBHM_FN(n) symhs_ ## n
#include <nbhm.h>

#define NBHM_IS_SET
#define NBHM_FN(n) objhs_ ## n
#include <nbhm.h>

thread_local bool linker_thread_init;
thread_local TB_Arena linker_tmp_arena;
thread_local TB_Arena linker_perm_arena;

#include "archives.c"
#include "ld_script.c"
#include "pe_linker.c"
#include "elf_linker.c"

TB_API TB_ExecutableType tb_system_executable_format(TB_System s) {
    switch (s) {
        case TB_SYSTEM_WINDOWS: return TB_EXECUTABLE_PE;
        case TB_SYSTEM_LINUX:   return TB_EXECUTABLE_ELF;
        default: tb_todo();     return TB_EXECUTABLE_UNKNOWN;
    }
}

////////////////////////////////
// Symbols
////////////////////////////////
static thread_local char* linker_bump_base;
static thread_local char* linker_bump_mark;

static thread_local char* linker_tmp_bump_base;
static thread_local char* linker_tmp_bump_mark;

char* tb_linker_local_push(void) {
    return linker_tmp_bump_mark;
}

void tb_linker_local_pop(char* savepoint) {
    if (savepoint == NULL) {
        savepoint = linker_tmp_bump_base;
    }

    log_trace("CLEAR %.3f KiB", (linker_tmp_bump_mark - savepoint) / 1024.0);
    linker_tmp_bump_mark = savepoint;
}

enum { TMP_BUFFER_CAP = 32<<20 };
void* tb_linker_alloc_local(size_t size) {
    cuikperf_region_start("alloc", NULL);
    if (linker_tmp_bump_base == NULL) {
        linker_tmp_bump_base = cuik__valloc(TMP_BUFFER_CAP);
        linker_tmp_bump_mark = linker_tmp_bump_base;
    }

    TB_ASSERT(linker_tmp_bump_mark - linker_tmp_bump_base < TMP_BUFFER_CAP);
    size = (size + 63) & ~63ull;

    char* ptr = linker_tmp_bump_mark;
    linker_tmp_bump_mark += size;
    cuikperf_region_end();
    return ptr;
}

void* tb_linker_moar_mem(size_t size) {
    if (linker_bump_base == NULL) {
        linker_bump_base = cuik__valloc(8ull << 30ull);
        linker_bump_mark = linker_bump_base;
    }

    TB_ASSERT(linker_bump_mark - linker_bump_base < (8ull << 30ull));
    size = (size + 63) & ~63ull;

    char* ptr = linker_bump_mark;
    linker_bump_mark += size;
    return ptr;
}

void tb_linker_free_mem(void* ptr, size_t size) {
    size = (size + 63) & ~63ull;
    char* tail = ((char*) ptr) + size;
    if (tail == linker_bump_mark) {
        linker_bump_mark = ptr;
    }
}

static uint32_t bcache_snoop_hash(BCache_File* file, uint32_t row_i) {
    uint32_t h = 0;
    h = tb__murmur3_mix(h, file->fd);
    h = tb__murmur3_mix(h, row_i);
    return tb__murmur3_finalize(h, 8) % BCACHE_MAX_SNOOPERS;
}

static void bcache_job_lock(BCache_Job* job) {
    FutexV old = 0;
    if (atomic_compare_exchange_strong(&job->wait.lock, &old, 1)) {
        return;
    }

    do {
        if (old == 2 || atomic_compare_exchange_strong(&job->wait.lock, &(FutexV){ 1 }, 2)) {
            // mark as contended
            futex_wait(&job->wait.lock, 2);
        }

        // leave the loop when we transition from 0 -> 2
        old = 0;
    } while (!atomic_compare_exchange_strong(&job->wait.lock, &old, 2));
}

static void bcache_job_unlock(BCache_Job* job) {
    if (atomic_fetch_sub(&job->wait.lock, 1) != 1) {
        job->wait.lock = 0;
        futex_signal(&job->wait.lock);
    }
}

static _Atomic int track_a, track_b, track_c;

static void region_start(const char* label, int x) {
    char buf[32];
    snprintf(buf, 32, "%d", x);
    cuikperf_region_start(label, buf);
}

void bcache_job_forward(TPool* pool, void** args) {
    TB_Linker* l    = args[0];
    BCache_Job* job = args[1];

    tb_linker_worker_init(l);
    if (job->fn(l, job, job->arg)) {
        tb_linker_job_done(l);
    }
}

static bool bcache_job_notify(TB_Linker* l, BCache_Job* job, size_t row_i, size_t snoop_slot, bool io_thread);
static void bcache_block_response(TPool* pool, TPool_ReadReq* req) {
    cuikperf_region_start("resp", NULL);
    TB_Linker* l  = req->args[0];
    BCache_File* file = req->args[1];
    size_t offset = req->offset;

    // publish page before walking entries
    size_t block = (offset / FILE_BLOCK_SIZE);
    uint64_t group_mask = UINT64_MAX >> (64 - (req->size / FILE_BLOCK_SIZE));
    uint64_t mask = group_mask << (block % 64);
    size_t row_i  = block / 64;

    assert(row_i < file->row_count);
    uint64_t commit = atomic_fetch_or(&file->rows[row_i].commit, mask) | mask;
    size_t width = req->size / FILE_BLOCK_SIZE;
    // printf("  COMP %d:[%8ld %8ld]\n", file->fd, block, block + width - 1);

    // notify all snoopers
    BCache_Job* tail = NULL;
    uint32_t first = bcache_snoop_hash(file, row_i) & -BCACHE_MAX_PROBES;
    FOR_N(i, 0, BCACHE_MAX_PROBES) {
        assert(first + i < BCACHE_MAX_SNOOPERS);
        BCache_Job* k = l->bcache.entries[first + i];
        if (k != NULL && k->file == file) {
            if (bcache_job_notify(l, k, row_i, first + i, true)) {
                void* args[2] = { l, k };
                tpool_add_task2(l->jobs.pool, k->no_more_reads, bcache_job_forward, 2, args);
            }
        }
    }

    tb_linker_job_done(l);
    cuikperf_region_end();

    if (tail != NULL) {
        cuikperf_region_start("tail", NULL);
        if (tail->fn(l, tail, tail->arg)) {
            tb_linker_job_done(l);
        }
        cuikperf_region_end();
    }
}

static void bcache_issue_raw_read2(TB_Linker* l, BCache_File* file, uint32_t first_block, uint32_t last_block, bool prefetch) {
    size_t first_word = first_block / 64;
    size_t last_word  = (last_block + 63) / 64;
    assert(first_word < last_word);
    assert(last_word <= file->row_count);

    FOR_N(i, first_word, last_word) {
        int bits_lo = first_block - i*64;
        int bits_hi = last_block  - i*64;
        if (bits_lo < 0)  { bits_lo = 0;  }
        if (bits_hi > 64) { bits_hi = 64; }

        uint64_t mask = (UINT64_MAX >> (64 - (bits_hi - bits_lo))) << bits_lo;

        // if reserve is 0, we flip it and issue the read.
        uint64_t curr = file->rows[i].reserve;
        while ((curr & mask) != mask) {
            uint64_t next = curr | mask;
            if (atomic_compare_exchange_strong(&file->rows[i].reserve, &curr, next)) {
                uint64_t fresh = ~curr & mask;
                while (fresh) {
                    size_t j = __builtin_ffsll(fresh) - 1;
                    size_t width = fresh == UINT64_MAX ? 64 : __builtin_ffsll(~(fresh >> j)) - 1;
                    if (width > 64) {
                        width = 64;
                    }

                    region_start("issue", width);
                    uint64_t block = i*64 + j;
                    uint64_t group_mask = UINT64_MAX >> (64 - width);
                    assert(block < file->block_count);

                    // issued, clear bit
                    fresh &= ~(group_mask << j);

                    size_t offset = block*FILE_BLOCK_SIZE;
                    uint8_t* buf = &file->raw_map[block*FILE_BLOCK_SIZE];
                    // printf("  READ %d:[%8lu %8lu] (%zu)\n", file->fd, block, block + width - 1, width);

                    l->jobs.count += 1;
                    tpool_io_read(l->jobs.pool, file->fd, offset, width*FILE_BLOCK_SIZE, buf, bcache_block_response, l, file, NULL, true);
                    cuikperf_region_end();
                }
                break;
            }
        }
    }
    tpool_io_read_flush(l->jobs.pool);
}

static int bcache_issue_raw_read(TB_Linker* l, BCache_Job* job, uint32_t first_block, uint32_t last_block) {
    size_t row_i = first_block / 64;
    BCache_File* file = job->file;
    assert(row_i < file->row_count);

    // base is megablock aligned
    int base = first_block & -64;
    int bits_lo = first_block - base;
    int bits_hi = last_block  - base;
    if (bits_lo < 0)  { bits_lo = 0;  }
    if (bits_hi > 64) { bits_hi = 64; }

    uint64_t mask = (UINT64_MAX >> (64 - (bits_hi - bits_lo))) << bits_lo;

    job->wait.snoop_row = row_i;
    job->wait.row_target = mask;

    // insert snooper
    int slot = -1;
    uint32_t first = bcache_snoop_hash(file, row_i) & -BCACHE_MAX_PROBES;
    for (;;) {
        FOR_N(i, 0, BCACHE_MAX_PROBES) {
            assert(first + i < BCACHE_MAX_SNOOPERS);
            BCache_Job* k = l->bcache.entries[first + i];
            if (k == NULL && atomic_compare_exchange_strong(&l->bcache.entries[first + i], &k, job)) {
                slot = first + i;
                goto done;
            }
        }

        tpool_io_sync(l->jobs.pool);
    }

    done:
    assert(slot >= 0);
    bcache_issue_raw_read2(l, file, base + bits_lo, base + bits_hi, false);
    return slot;
}

// must be called with the job lock already held
static bool bcache_job_notify(TB_Linker* l, BCache_Job* job, size_t row_i, size_t snoop_slot, bool io_thread) {
    for (;;) {
        // We'll either exit due to a row mismatch or because
        // we aren't responsible for row update here (someone
        // beat us to it).
        bcache_job_lock(job);
        if (job->wait.snoop_row != row_i) {
            bcache_job_unlock(job);
            return false;
        }

        BCache_File* file = job->file;
        assert(job->wait.snoop_row < file->row_count);
        uint64_t curr   = file->rows[job->wait.snoop_row].commit;
        uint64_t target = job->wait.row_target;

        if (target == 0 || (curr & target) != target) {
            // track_c += !io_thread;
            bcache_job_unlock(job);
            return false;
        }

        int delta = tb_popcount64(target);
        job->wait.row_target = 0;

        uint32_t head = (job->wait.head += delta);
        uint32_t tail = job->wait.tail;
        assert(head <= tail);

        // Remove job from snoop list
        assert(snoop_slot < BCACHE_MAX_SNOOPERS);
        assert(l->bcache.entries[snoop_slot] == job);
        l->bcache.entries[snoop_slot] = NULL;
        bcache_job_unlock(job);

        if (head == tail) {
            // We've completed the read request, resume
            // printf("NOTIFY %p\n", job->arg);
            // track_b++;

            uint64_t read_end = cuik_time_in_nanos();
            if (0 && job->read_start) {
                char str[32];
                snprintf(str, 32, "read%d", delta);

                cuikperf_region_start3(str, 1000 + job->id, job->read_start);
                cuikperf_region_end3(1000 + job->id, read_end);
            }
            return true;
        } else {
            // If we're doing a big read then this is the time to re-install
            // a new snoop row.
            snoop_slot = bcache_issue_raw_read(l, job, head, tail);
            row_i = job->wait.snoop_row;
        }
    }
}

bool tb_linker_input_fn(TB_Linker* l, BCache_Job* job, void* arg) {
    TB_LinkerObject* obj = arg;

    if (obj->step == NULL) {
        cuikperf_region_start("classify", NULL);
        bool ready = l->vtbl.classify_input(l, job, obj);
        cuikperf_region_end();

        if (!ready) {
            return false;
        }
        assert(obj->step != NULL);
    }

    TB_Slice name = tb_linker_get_base_name(obj->name);

    #if 1
    char foo[256];
    int n = snprintf(foo, 256, "step: %.*s", (int) name.length, name.data);
    foo[255] = 0;

    cuikperf_region_start(foo, NULL);
    #else
    cuikperf_region_start2("Step", name.length, (const char*) name.data);
    #endif

    log_debug("Step '%.*s' (%#"PRIx64")", (int) name.length, (const char*) name.data, obj->offset);

    TB_Slice content = { &obj->file->raw_map[obj->offset], PREFETCH_BLOCK_SIZE };
    char* sp  = tb_linker_local_push();
    bool done = obj->step(l, job, obj, content);
    tb_linker_local_pop(sp);
    cuikperf_region_end();

    return done;
}

static bool bcache_read_defer(TB_Linker* l, BCache_Job* job, void* arg) {
    TB_LinkerObject* obj = arg;
    size_t limit = obj->offset + PREFETCH_BLOCK_SIZE;
    if (limit > obj->file->size) {
        limit = obj->file->size;
    }
    assert(obj->offset < limit);
    size_t size = limit - obj->offset;

    char aaa[16];
    snprintf(aaa, 16, "%zu", size);
    cuikperf_region_start("defer_read", aaa);

    if (!tb_linker_job_read_FAST(l, job, obj->offset, size, NULL)) {
        cuikperf_region_end();
        return false;
    }

    job->fn = tb_linker_input_fn;
    bool d = job->fn(l, job, job->arg);
    cuikperf_region_end();
    return d;
}

// Begin job in an idle state
_Atomic int job_counter;
BCache_Job* tb_linker_job_new(TB_Linker* l, BCache_File* file, BCache_Fn* fn, void* arg, size_t extra) {
    l->jobs.count += 1;
    BCache_Job* job = tb_linker_moar_mem(sizeof(BCache_Job) + extra);
    *job = (BCache_Job){ .id = ++job_counter, .file = file, .fn = fn, .arg = arg, .no_more_reads = false };
    return job;
}

// Ask to read in the background
void tb_linker_job_prefetch(TB_Linker* l, BCache_File* file, size_t offset, size_t size) {
    cuikperf_region_start("prefetch", NULL);

    // Read in aligned blocks
    size_t first_block = offset / FILE_BLOCK_SIZE;
    size_t last_block  = (offset + size + FILE_BLOCK_SIZE - 1) / FILE_BLOCK_SIZE;
    assert(first_block < last_block);
    assert(last_block <= file->block_count);

    bcache_issue_raw_read2(l, file, first_block, last_block, false);
    cuikperf_region_end();
}

bool tb_linker_job_is_cached(TB_Linker* l, BCache_File* file, size_t offset, size_t size) {
    if (size == 0) {
        return true;
    }

    // Read in aligned blocks
    size_t first_block = offset / FILE_BLOCK_SIZE;
    size_t last_block  = (offset + size + FILE_BLOCK_SIZE - 1) / FILE_BLOCK_SIZE;
    size_t first_word  = first_block / 64;
    size_t last_word   = (last_block + 63) / 64;
    assert(first_block < last_block);
    assert(last_block <= file->block_count);

    // Fast path, check if bits are committed
    bool ready = true;
    size_t first_miss = 0;
    FOR_N(i, first_word, last_word) {
        int bits_lo = first_block - (i*64);
        int bits_hi = last_block  - (i*64);
        if (bits_lo < 0)  { bits_lo = 0;  }
        if (bits_hi > 64) { bits_hi = 64; }
        uint64_t mask = (UINT64_MAX >> (64 - (bits_hi - bits_lo))) << bits_lo;

        uint64_t curr = file->rows[i].commit;
        if ((curr & mask) != mask) {
            first_miss = i*64 + __builtin_ffsll(~curr & mask) - 1;
            ready = false;
            break;
        }
    }

    return ready;
}

bool tb_linker_job_read_FAST(TB_Linker* l, BCache_Job* job, size_t offset, size_t size, void** buffer) {
    BCache_File* file = job->file;
    if (buffer) {
        *buffer = &file->raw_map[offset];
    }

    if (size == 0) {
        return true;
    }

    // printf("READ_REQ[%d]: %zu %zu (%.f MiB)\n", job->id, offset, size, size / (1024.0f * 1024.0f));

    // Read in aligned blocks
    size_t first_block = offset / FILE_BLOCK_SIZE;
    size_t last_block  = (offset + size + FILE_BLOCK_SIZE - 1) / FILE_BLOCK_SIZE;
    size_t first_word  = first_block / 64;
    size_t last_word   = (last_block + 63) / 64;
    assert(first_block < last_block);
    assert(last_block <= file->block_count);

    // Fast path, check if bits are committed
    bool ready = true;
    size_t first_miss = last_block;
    FOR_N(i, first_word, last_word) {
        int bits_lo = first_block - (i*64);
        int bits_hi = last_block  - (i*64);
        if (bits_lo < 0)  { bits_lo = 0;  }
        if (bits_hi > 64) { bits_hi = 64; }
        uint64_t mask = (UINT64_MAX >> (64 - (bits_hi - bits_lo))) << bits_lo;

        uint64_t curr = file->rows[i].commit;
        if ((curr & mask) != mask) {
            first_miss = i*64 + __builtin_ffsll(~curr & mask) - 1;
            ready = false;
            break;
        }
    }

    if (ready) {
        return true;
    }

    cuikperf_region_start("read req", NULL);

    // Issue megablock load
    assert(first_miss < last_block);
    job->wait.head = first_miss;
    job->wait.tail = last_block;
    job->read_start = cuik_time_in_nanos();

    int slot = bcache_issue_raw_read(l, job, first_miss, last_block);

    // If there's in-progress writes to blocks we care about then just snooping
    // won't catch those completions, we need to at least check that the base. If
    // we're late to notifying the first snoop then we can gave up here because whoever
    // saw it clearly... saw it so we can leave him responsible.
    if (!bcache_job_notify(l, job, first_miss / 64, slot, false)) {
        // printf("WAIT %p\n", job->arg);
        // track_a++;
        cuikperf_region_end();
        return false;
    }

    cuikperf_region_end();
    // tpool_add_task2(l->jobs.pool, hi_prio, bcache_job_forward, 2, args);
    return true;
}

void tb_linker_job_read(TB_Linker* l, BCache_Job* job, size_t offset, size_t size, void** buffer) {
    if (tb_linker_job_read_FAST(l, job, offset, size, NULL)) {
        void* args[2] = { l, job };
        tpool_add_task2(l->jobs.pool, job->no_more_reads, bcache_job_forward, 2, args);
    }
}

void tb_linker_job_file(BCache_Job* job, BCache_File* file) {
    job->file = file;
}

void tb_linker_issue_prefetch(TB_Linker* l, TB_LinkerObject* obj) {
    // If there's too much stuff in motion, just push to worker and queue IO later
    if (1) { // && tpool_is_high_io_load(l->jobs.pool)) {
        BCache_Job* job = tb_linker_job_new(l, obj->file, bcache_read_defer, obj, 0);

        void* args[2] = { l, job };
        tpool_add_task2(l->jobs.pool, job->no_more_reads, bcache_job_forward, 2, args);
    } else {
        BCache_Job* job = tb_linker_job_new(l, obj->file, tb_linker_input_fn, obj, 0);

        size_t limit = obj->offset + PREFETCH_BLOCK_SIZE;
        if (limit > obj->file->size) {
            limit = obj->file->size;
        }
        assert(obj->offset < limit);

        size_t size = limit - obj->offset;
        if (tb_linker_job_read_FAST(l, job, obj->offset, size, NULL)) {
            void* args[2] = { l, job };
            tpool_add_task2(l->jobs.pool, job->no_more_reads, bcache_job_forward, 2, args);
        }
    }
}

////////////////////////////////
// Array reader
////////////////////////////////
enum { ARRAY_READER_MUNCH = 8*1024, ARRAY_READER_INITIAL_PREFETCH = 16*1024 };

void bcache_array_reader_init(BCache_ArrayReader* reader, BCache_File* file, size_t offset, size_t size) {
    *reader = (BCache_ArrayReader){
        .file = file,
        .head = offset,
        .tail = offset,
        .limit = offset + size,
        .ra_dist = ARRAY_READER_INITIAL_PREFETCH,
    };
}

void bcache_array_reader_seek(TB_Linker* l, BCache_ArrayReader* reader, BCache_Job* job, size_t pos) {
    // We'll move the head, if it overshoots the tail that's fine but that's a sign we need
    // to reset the prefetching engine.
    if (pos > reader->tail) {
        reader->la_index = 0;
        reader->ra_index = 0;
        reader->ra_dist = ARRAY_READER_INITIAL_PREFETCH;
        reader->tail = pos;
    }
    reader->head = pos;
}

bool bcache_array_reader_consume(TB_Linker* l, BCache_ArrayReader* reader, BCache_Job* job, size_t size, bool force) {
    size_t next_head = smin(reader->head + size, reader->limit);
    if ((force || next_head > reader->tail) && reader->tail < reader->limit) {
        // Must fit latest access
        size_t next_tail = smax(next_head, reader->tail + ARRAY_READER_MUNCH);
        // Must not cross limit
        next_tail = smin(next_tail, reader->limit);

        // Direct readahead
        size_t read_start = reader->tail;
        size_t read_end   = next_tail;
        // Align to blocks
        read_start = read_start & -FILE_BLOCK_SIZE;
        read_end   = (read_end + FILE_BLOCK_SIZE) & -FILE_BLOCK_SIZE;
        reader->tail = read_end;

        // Prefetch
        if (read_end >= reader->la_index) {
            size_t prefetch_start = smax(reader->ra_index, read_end);
            size_t prefetch_end   = smin(prefetch_start + reader->ra_dist, reader->limit);
            // Update readahead window
            reader->ra_index = prefetch_end;
            reader->la_index = prefetch_start + (reader->ra_dist / 2);
            // Align to blocks
            prefetch_start = prefetch_start & -FILE_BLOCK_SIZE;
            prefetch_end   = (prefetch_end + FILE_BLOCK_SIZE - 1) & -FILE_BLOCK_SIZE;

            if (prefetch_end > prefetch_start) {
                //printf("PREF %zu, %zu (%zu)\n", prefetch_start / FILE_BLOCK_SIZE, prefetch_end / FILE_BLOCK_SIZE, (prefetch_end - prefetch_start) / FILE_BLOCK_SIZE);
                cuikperf_region_start("prefetch", NULL);
                bcache_issue_raw_read2(l, reader->file, prefetch_start / FILE_BLOCK_SIZE, prefetch_end / FILE_BLOCK_SIZE, true);
                cuikperf_region_end();
            }

            reader->ra_dist *= 2;
            if (reader->ra_dist > LINKER_MAX_READAHEAD) {
                reader->ra_dist = LINKER_MAX_READAHEAD;
            }
        }

        // Immediate ask for more bytes
        bool v = tb_linker_job_read_FAST(l, job, read_start, read_end - read_start, NULL);
        //printf("READ %zu, %zu (%c)\n", read_start / FILE_BLOCK_SIZE, read_end / FILE_BLOCK_SIZE, v ? 'Y' : 'N');
        if (!v) {
            return false;
        }
    }

    reader->head = next_head;
    return true;
}

void tb_linker_worker_init(TB_Linker* l) {
    if (!linker_thread_init) {
        linker_thread_init = true;
        tb_arena_create(&linker_perm_arena, "LinkerPerm");
        tb_arena_create(&linker_tmp_arena, "LinkerTmp");
    }
}

void tb_linker_job_submit_1(TB_Linker* l, tpool_task_proc* fn, void* arg) {
    if (l->jobs.pool != NULL) {
        #if CUIK_ALLOW_THREADS
        l->jobs.count += 1;
        tpool_add_task(l->jobs.pool, false, fn, arg);
        #else
        abort(); // Unreachable
        #endif
    } else {
        fn(NULL, &arg);
    }
}

void tb_linker_job_submit_N(TB_Linker* l, tpool_task_proc* fn, int count, void** args) {
    if (l->jobs.pool != NULL) {
        #if CUIK_ALLOW_THREADS
        l->jobs.count += 1;
        tpool_add_task2(l->jobs.pool, false, fn, count, args);
        #else
        abort(); // Unreachable
        #endif
    } else {
        fn(NULL, args);
    }
}

void tb_linker_job_done(TB_Linker* l) {
    if (l->jobs.pool != NULL) {
        int old = ++l->jobs.done;
        assert(old <= l->jobs.count);

        if (old == l->jobs.count) {
            futex_signal(&l->jobs.done);
        }
    }
}

TB_Linker* tb_linker_create(TB_ExecutableType exe, TB_Arch arch, TPool* tp) {
    TB_Linker* l = cuik_aligned_alloc(sizeof(TB_Linker), alignof(TB_Linker));
    memset(l, 0, sizeof(TB_Linker));
    l->target_arch = arch;
    l->jobs.pool = tp;
    mtx_init(&l->lock, mtx_plain);

    CUIK_TIMED_BLOCK("I/O thread prep") {
        tpool_io_prep_all(l->jobs.pool);
    }

    CUIK_TIMED_BLOCK("Alloc tables") {
        l->symbols  = nbhm_alloc(1000000);
        // l->symbols  = nbhm_alloc(1000);
        l->sections = nbhs_alloc(16);
        l->imports  = nbhs_alloc(256);
        l->libs     = nbhs_alloc(32);
        l->objects  = nbhs_alloc(10000);
        l->unresolved_symbols = nbhs_alloc(16);
    }

    switch (exe) {
        case TB_EXECUTABLE_PE: l->vtbl = tb__linker_pe; break;
        case TB_EXECUTABLE_ELF: l->vtbl = tb__linker_elf; break;
        default: break;
    }

    l->vtbl.init(l);
    return l;
}

void tb_linker_set_subsystem(TB_Linker* l, TB_WindowsSubsystem subsystem) {
    l->subsystem = subsystem;
}

void tb_linker_set_entrypoint(TB_Linker* l, const char* name) {
    l->entrypoint = name;
}

static char* linker_newstr(size_t len, const char* path) {
    char* newstr = cuik_malloc(len + 1);
    memcpy(newstr, path, len);
    newstr[len] = 0;
    return newstr;
}

void tb_linker_add_libpath(TB_Linker* l, const char* path) {
    dyn_array_put(l->libpaths, linker_newstr(strlen(path), path));
}

static void print_name(TB_Slice name) {
    size_t slash = 0;
    FOR_REV_N(i, 0, name.length) {
        if (name.data[i] == '/' || name.data[i] == '\\') {
            slash = i + 1;
            break;
        }
    }

    printf("%.*s", (int) (name.length - slash), (const char*) name.data + slash);
}

static bool is_symbol_defined(TB_LinkerSymbol* sym) {
    return sym->tag != TB_LINKER_SYMBOL_UNKNOWN && sym->tag != TB_LINKER_SYMBOL_LAZY;
}

void tb_linker_print_map(TB_Linker* l) {
    #if 1
    printf(" Start         Length     Name                   Class\n");
    dyn_array_for(i, l->sections_arr) {
        TB_LinkerSection* s = l->sections_arr[i];

        uint32_t mask = IMAGE_SCN_CNT_CODE | IMAGE_SCN_MEM_READ | IMAGE_SCN_MEM_EXECUTE;
        bool is_code = (s->flags & mask) == mask;

        int len = printf(" %04x:%08zx %08zxH %.*s", s->segment->number, s->offset, s->size, (int) s->name.length, s->name.data);
        printf("%*s%s\n", 49 - len, "", is_code ? "CODE" : "DATA");
    }

    DynArray(TB_LinkerSymbol*) symbols = NULL;
    NBHM_FOR(e, &l->symbols) {
        TB_LinkerSymbol* sym = tb_linker_root_symbol(l, e.v);
        if ((sym->tag == TB_LINKER_SYMBOL_NORMAL || sym->tag == TB_LINKER_SYMBOL_COMDAT) && (sym->normal.piece->flags & TB_LINKER_PIECE_LIVE)) {
            dyn_array_put(symbols, sym);
        }
    }
    qsort(symbols, dyn_array_length(symbols), sizeof(TB_LinkerSymbol*), compare_symbols);

    TB_LinkerSection* text  = tb_linker_find_section(l, ".text");
    uint32_t trampoline_rva = text->segment->address + l->trampoline_pos;

    printf("\n  Address         Publics by Value              Rva+Base               Lib:Object\n\n");
    dyn_array_for(i, symbols) {
        TB_LinkerSymbol* sym = symbols[i];

        uint32_t secidx = 0;
        uint32_t secrel = 0;
        if ((sym->tag == TB_LINKER_SYMBOL_NORMAL || sym->tag == TB_LINKER_SYMBOL_COMDAT) && sym->normal.piece->parent->segment) {
            secidx = sym->normal.piece->parent->segment->number;
            secrel = sym->normal.piece->offset + sym->normal.piece->parent->offset + sym->normal.secrel;
        } else if (sym->tag == TB_LINKER_SYMBOL_IMPORT) {
            secrel = sym->import.ordinal;
        }

        int len = printf(" %04"PRIx32":%08"PRIx32"       %.*s", secidx, secrel, (int) sym->name.length, sym->name.data);
        // add padding
        printf("%*s", len < 80 ? 80 - len : 1, "");
        if (sym->tag == TB_LINKER_SYMBOL_NORMAL || sym->tag == TB_LINKER_SYMBOL_COMDAT) {
            print_name(sym->normal.piece->obj->name);
            printf(" (%#"PRIx32")", sym->normal.piece->order);
        } else if (sym->tag == TB_LINKER_SYMBOL_IMPORT) {
            printf(" (%"PRIx32", %d)", trampoline_rva + sym->import.ds_address, sym->import.thunk_id);
        }
        printf("\n");
    }
    dyn_array_destroy(symbols);
    #else
    size_t cnt = 0;
    NBHM_FOR(e, &l->symbols) {
        TB_LinkerSymbol* sym = tb_linker_root_symbol(l, e.v);
        cnt++;

        // printf("  %d %.*s\n", sym->tag, (int) sym->name.length, sym->name.data);
    }
    printf("\n COUNT: %zu\n", cnt);
    #endif
}

bool tb__linker_is_library_new(TB_Linker* l, const char* file_name) {
    tb_linker_worker_init(l);

    size_t len = strlen(file_name);
    char* str = tb_arena_alloc(&linker_perm_arena, len + 1);
    memcpy(str, file_name, len);
    str[len] = 0;

    bool found = strhs_get(&l->libs, str);
    tb_arena_free(&linker_perm_arena, str, len + 1);
    return !found;
}

TB_Slice tb_linker_get_base_name(TB_Slice name) {
    FOR_REV_N(i, 0, name.length) {
        if (name.data[i] == '/' || name.data[i] == '\\') {
            return (TB_Slice){ name.data + i + 1, name.length - (i + 1) };
        }
    }
    return name;
}

static void* alloc_safe(size_t size) {
    size_t base = 4096 - (size & 4095);
    base += 8192;

    size += base;
    size += 8192;

    char* data = cuik__valloc(size);
    int res = mprotect(&data[size - 8192], 8192, PROT_NONE);
    return &data[base];
}

static BCache_File* bcache_open(int fd, size_t size) {
    assert(fd > 0);

    size_t blocks = (size + FILE_BLOCK_SIZE - 1) / FILE_BLOCK_SIZE;
    size_t word_count = (blocks + 63) / 64;

    BCache_File* file = tb_linker_moar_mem(sizeof(BCache_File) + word_count*sizeof(BCache_Row));
    file->fd   = fd;
    file->size = size;
    file->block_count = blocks;
    file->row_count = word_count;
    file->raw_map = cuik__valloc(word_count * 64 * FILE_BLOCK_SIZE);
    memset(file->rows, 0, word_count*sizeof(BCache_Row));
    assert(file->raw_map);

    // file->raw_map = mmap(NULL, size, PROT_NONE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    // log_debug("OPEN %p %p", file->raw_map, file->raw_map + size - 1);
    return file;
}

void tb_linker_forward_input(TPool* pool, void** args) {
    cuikperf_region_start("forward", NULL);
    TB_LinkerObject* obj = args[0];
    TB_Linker* l = obj->linker;
    const char* file_name = (const char*) obj->name.data;
    tb_linker_worker_init(obj->linker);
    log_info("Loading input: %s", file_name);

    size_t size;
    int fd = open_file(file_name, &size);
    if (fd < 0) {
        printf("tblink: could not find file: %s\n", file_name);
        goto done;
    }

    obj->size = size;
    obj->file = bcache_open(fd, size);

    TB_LinkerObject* k = objhs_intern(&l->objects, obj);
    if (obj != k) {
        printf("DOUBLE OBJECT FILE!!!\n");
        abort();
    }

    tb_linker_issue_prefetch(l, obj);

    done:
    cuikperf_region_end();
    tb_linker_job_done(l);
}

static void linker_job_find_lib(TPool* pool, void** args) {
    TB_Linker* l = args[0];
    char* str = args[1];
    uint64_t t = (uint64_t) args[2];

    cuikperf_region_start("find lib", str);
    tb_linker_worker_init(l);

    size_t size;
    char resolved_path[FILENAME_MAX];
    int fd = l->vtbl.find_lib(l, str, resolved_path, &size);
    if (fd < 0) {
        goto done;
    }

    size_t newlen = strlen(resolved_path);
    char* newstr = linker_newstr(newlen, resolved_path);

    TB_LinkerArchive* lib_file = tb_arena_alloc(&linker_perm_arena, sizeof(TB_LinkerArchive));
    *lib_file = (TB_LinkerArchive){ {
            .name   = { (const uint8_t*) newstr, newlen },
            .linker = l,
            .time   = t,
            .size   = size,
        }, .member_pos = 8 };

    lib_file->header.size = size;
    lib_file->header.file = bcache_open(fd, size);
    bcache_array_reader_init(&lib_file->reader, lib_file->header.file, 8, lib_file->header.size);

    log_info("Loading input: %s %p %d %p", resolved_path, lib_file->header.file, fd, lib_file->header.file->raw_map);
    tb_linker_issue_prefetch(l, &lib_file->header);

    done:
    cuikperf_region_end();
    tb_linker_job_done(l);
}

void tb_linker_append_object(TB_Linker* l, const char* file_name) {
    CUIK_TIMED_BLOCK("append_obj") {
        TB_LinkerObject* obj = tb_arena_alloc(&linker_perm_arena, sizeof(TB_LinkerObject));
        *obj = (TB_LinkerObject){
            .name   = { (const uint8_t*) file_name, strlen(file_name) },
            .linker = l,
            .time   = atomic_fetch_add(&l->time, 0x100000000),
        };

        if (l->jobs.pool != NULL && tpool_num_threads(l->jobs.pool) > 1) {
            // Push to a worker to distribute the I/O better
            tb_linker_job_submit_1(l, tb_linker_forward_input, obj);
        } else {
            l->jobs.count += 1;

            void* arg = obj;
            tb_linker_forward_input(l->jobs.pool, &arg);
        }
    }
}

void tb_linker_append_library(TB_Linker* l, const char* file_name) {
    tb_linker_worker_init(l);

    size_t len = strlen(file_name);
    char* str = tb_arena_alloc(&linker_perm_arena, len + 1);
    memcpy(str, file_name, len);
    str[len] = 0;

    if (strhs_intern(&l->libs, str) != str) {
        tb_arena_free(&linker_perm_arena, str, len + 1);
        return;
    }

    uint64_t time = atomic_fetch_add(&l->time, 0x100000000);
    void* args[] = { l, str, (void*) time };
    tb_linker_job_submit_N(l, linker_job_find_lib, 3, args);
}

void tb_linker_append_module(TB_Linker* l, TB_Module* m) {
    #ifdef CONFIG_HAS_TB
    /* tb_linker_worker_init(l);

    size_t newlen = sizeof("Module")-1;
    char* newstr = linker_newstr(newlen, "Module");

    TB_LinkerObject* obj = tb_arena_alloc(&linker_perm_arena, sizeof(TB_LinkerObject));
    *obj = (TB_LinkerObject){
    .name   = { (const uint8_t*) newstr, newlen },
    .linker = l,
    .module = m,
    .time   = atomic_fetch_add(&l->time, 0x100000000),
    };
    tb_linker_job_submit_1(l, l->vtbl.append_module, obj);
    #else */
    assert(0 && "Not supported");
    #endif
}

bool tb_linker_export(TB_Linker* l, const char* file_name) {
    return l->vtbl.export(l, file_name);
}

static int compare_str(const void* a, const void* b) {
    const char* aa = *(const char**) a;
    const char* bb = *(const char**) b;
    return strcmp(aa, bb);
}

void tb_linker_barrier(TB_Linker* l) {
    // finish up parsing all the object file tasks
    cuikperf_region_start("barrier", NULL);
    if (l->jobs.pool != NULL) {
        #if CUIK_ALLOW_THREADS
        assert(dyn_array_length(l->worklist) == 0);
        tpool_wait_for_jobs(l->jobs.pool, &l->jobs.done, &l->jobs.count);
        #else
        abort(); // Unreachable
        #endif
    } else {
        abort();
    }
    cuikperf_region_end();
}

#include "linker_resolve.c"

void tb_linker_complete_appends(TB_Linker* l) {
    cuikperf_region_start("complete", NULL);
    bool repeat;
    do {
        // Process input files
        tb_linker_barrier(l);
        // Resolve lazy syms and COMDAT
        tb_linker_resolve_syms(l);

        log_info("LINKER BARRIER!");

        mtx_lock(&l->lock);
        qsort(l->default_libs, dyn_array_length(l->default_libs), sizeof(const char*), compare_str);

        dyn_array_for(i, l->alternate_names) {
            TB_LinkerCmd cmd = l->alternate_names[i];

            // if "from" is not defined, we used "to". if it's been defined
            // at this point, we don't add the weak link.
            TB_LinkerSymbol* from = tb_linker_find_symbol(l, cmd.from);
            if (from == NULL || from->tag == TB_LINKER_SYMBOL_UNKNOWN || from->tag == TB_LINKER_SYMBOL_LAZY) {
                if (from == NULL) {
                    from = tb_linker_import_symbol(l, cmd.from);
                }

                TB_LinkerSymbol* to = tb_linker_import_symbol(l, cmd.to);
                tb_linker_symbol_weak(l, from, to);
            }
        }

        // once we've completed whatever jobs we can do another round of defaultlibs
        dyn_array_for(i, l->default_libs) {
            tb_linker_append_library(l, l->default_libs[i]);
        }
        repeat = dyn_array_length(l->worklist) > 0 || dyn_array_length(l->default_libs) > 0;
        dyn_array_clear(l->default_libs);
        // dyn_array_clear(l->alternate_names);
        mtx_unlock(&l->lock);
    } while (repeat);
    cuikperf_region_end();

    /* FOR_N(i, 0, 1000) {
    printf("%zu;%d;%d\n", i, histo1[i], histo2[i]);
    } */
}

void tb_linker_destroy(TB_Linker* l) {
    cuik_free(l);
}

TB_LinkerSectionPiece* tb_linker_get_piece(TB_Linker* l, TB_LinkerSymbol* restrict sym) {
    if (sym && (sym->tag == TB_LINKER_SYMBOL_NORMAL || sym->tag == TB_LINKER_SYMBOL_COMDAT || sym->tag == TB_LINKER_SYMBOL_TB)) {
        return sym->normal.piece;
    }

    return NULL;
}

size_t tb__get_symbol_pos(TB_Symbol* s) {
    if (s->tag == TB_SYMBOL_FUNCTION) {
        return ((TB_Function*) s)->output->code_pos;
    } else if (s->tag == TB_SYMBOL_GLOBAL) {
        return ((TB_Global*) s)->pos;
    } else {
        tb_todo();
    }
}

uint64_t tb__get_symbol_rva(TB_LinkerSymbol* sym) {
    if (sym->tag == TB_LINKER_SYMBOL_ABSOLUTE) {
        return 0;
    } else if (sym->tag == TB_LINKER_SYMBOL_IMAGEBASE) {
        return sym->imagebase;
    } else if (sym->tag == TB_LINKER_SYMBOL_IMPORT) {
        return 0x80000000 + sym->import.thunk_id;
    }

    // normal or TB
    assert(sym->tag == TB_LINKER_SYMBOL_NORMAL || sym->tag == TB_LINKER_SYMBOL_COMDAT || sym->tag == TB_LINKER_SYMBOL_TB);
    TB_LinkerSectionPiece* piece = sym->normal.piece;

    uint32_t rva = piece->parent->segment->address + piece->parent->offset + piece->offset;
    if (sym->tag == TB_LINKER_SYMBOL_NORMAL || sym->tag == TB_LINKER_SYMBOL_COMDAT) {
        return rva + sym->normal.secrel;
    }

    TB_Symbol* s = sym->tb.sym;
    if (s->tag == TB_SYMBOL_FUNCTION) {
        TB_Function* f = (TB_Function*) s;
        assert(f->output != NULL);

        return rva + f->output->code_pos;
    } else if (s->tag == TB_SYMBOL_GLOBAL) {
        return rva + ((TB_Global*) s)->pos;
    } else {
        tb_todo();
    }
}

size_t tb__pad_file(uint8_t* output, size_t write_pos, char pad, size_t align) {
    size_t align_mask = align - 1;
    size_t end = (write_pos + align_mask) & ~align_mask;
    if (write_pos != end) {
        memset(output + write_pos, 0, end - write_pos);
        write_pos = end;
    }
    return write_pos;
}

// TODO(NeGate): I'm 99% sure this doesn't need locks, because both section pieces are being exclusively
// owned by the same object file (and thus the one thread constructing them).
void tb_linker_associate(TB_Linker* l, TB_LinkerSectionPiece* a, TB_LinkerSectionPiece* b) {
    dyn_array_put(a->assoc, b);
}

TB_LinkerSegment* tb_linker_find_segment(TB_Linker* linker, const char* name) {
    DynArray(TB_LinkerSegment*) segments = linker->segments;

    size_t length = strlen(name);
    size_t i = 0, segment_count = dyn_array_length(segments);
    for (; i < segment_count; i++) {
        if (segments[i]->name.length == length && memcmp(segments[i]->name.data, name, length) == 0) {
            return segments[i];
        }
    }

    return NULL;
}

TB_LinkerSymbol* tb_linker_root_symbol(TB_Linker* l, TB_LinkerSymbol* sym) {
    // private/static symbols don't have an entry in the global symbol table, which
    // also makes their pointers stable and their data immutable.
    //
    // Defined Non-COMDAT symbols can never be redefined so whatever is in the symbol
    // map is the correct answer
    if (sym == NULL || (sym->flags & TB_LINKER_SYMBOL_GLOBAL) == 0) {
        return sym;
    }

    #if 1
    TB_LinkerSymbol* root = atomic_load_explicit(&sym->root, memory_order_acquire);
    if (root == NULL) {
        return sym;
    }

    // this really doesn't need to be acquire, maybe relaxed?
    int path_length = 0;
    TB_LinkerSymbol *base = sym, *next;
    while (next = atomic_load_explicit(&sym->root, memory_order_acquire), next) {
        sym = next, path_length++;
    }

    if (path_length > 1) {
        cuikperf_region_start("compress", NULL);
        // path compression
        while (next = atomic_load_explicit(&base->root, memory_order_acquire), next) {
            atomic_store_explicit(&base->root, sym, memory_order_release);
            base = next;
        }
        cuikperf_region_end();
    }
    #else
    TB_LinkerSymbol* root = atomic_load_explicit(&sym->root, memory_order_acquire);
    if (root == NULL) {
        root = symhs_geth(&l->symbols, &sym->name, sym->hash_cache);

        // the answer should be deterministic at this point so we could just
        // relaxed store and hope for the best.
        atomic_store_explicit(&sym->root, root, memory_order_release);
    }
    #endif

    return sym;
}

TB_LinkerSection* tb_linker_find_section(TB_Linker* l, const char* name) {
    TB_Slice str = { (const uint8_t*) name, strlen(name) };
    return namehs_get(&l->sections, &str);
}

TB_LinkerSection* tb_linker_find_or_create_section(TB_Linker* l, size_t name_len, const char* name, uint32_t flags) {
    TB_LinkerSection* s = tb_linker_moar_mem(sizeof(TB_LinkerSection));
    *s = (TB_LinkerSection){ .name = { (const uint8_t*) name, name_len }, .flags = flags };

    TB_LinkerSection* k = namehs_intern(&l->sections, s);
    if (s != k) {
        tb_linker_free_mem(s, sizeof(TB_LinkerSymbol));
        return k;
    }
    return s;
}

TB_LinkerSectionPiece* tb_linker_append_piece(TB_LinkerSection* section, int kind, size_t size, TB_LinkerObject* obj) {
    // cuikperf_region_start("L", NULL);
    TB_LinkerSectionPiece* piece = tb_linker_moar_mem(sizeof(TB_LinkerSectionPiece));
    *piece = (TB_LinkerSectionPiece){
        .kind   = kind,
        .parent = section,
        .obj    = obj,
        .size   = size,
    };
    // cuikperf_region_end();

    atomic_fetch_add(&section->piece_count, 1);

    // normal LL insert
    TB_LinkerSectionPiece* old_top;
    do {
        old_top = atomic_load(&section->list);
        piece->next = old_top;
    } while (!atomic_compare_exchange_strong(&section->list, &old_top, piece));

    return piece;
}

void tb_linker_merge_sections(TB_Linker* linker, TB_LinkerSection* from, TB_LinkerSection* to) {
    if (from == NULL) {
        return;
    } else if (from->list != NULL) {
        // move all parents (probably slow too, infrequent enough tho)
        TB_LinkerSectionPiece* list = from->list;
        TB_LinkerSectionPiece* last = NULL;
        while (list != NULL) {
            last = list;
            list->parent = to;
            list = atomic_load_explicit(&list->next, memory_order_relaxed);
        }

        if (last != NULL) {
            last->next = to->list;
            to->list = from->list;
        }
    }

    to->piece_count += from->piece_count;
    from->generic_flags |= TB_LINKER_SECTION_DISCARD;
    from->piece_count = 0;
    from->list = NULL;
}

TB_LinkerSymbol* tb_linker_find_symbol(TB_Linker* l, TB_Slice name) {
    return symhs_get(&l->symbols, &name);
}

TB_LinkerSymbol* tb_linker_find_symbol2(TB_Linker* l, const char* name) {
    TB_Slice str = { (const uint8_t*) name, strlen(name) };
    return symhs_get(&l->symbols, &str);
}

TB_LinkerSymbol* tb_linker_import_symbol(TB_Linker* l, TB_Slice name) {
    TB_LinkerSymbol* s = tb_arena_alloc(&linker_perm_arena, sizeof(TB_LinkerSymbol));
    *s = (TB_LinkerSymbol){ .name = name, .tag = TB_LINKER_SYMBOL_UNKNOWN };
    return tb_linker_symbol_insert(l, s, true);
}

TB_LinkerSymbol* tb_linker_new_symbol(TB_Linker* l, size_t len, const char* name) {
    TB_LinkerSymbol* s = tb_arena_alloc(&linker_perm_arena, sizeof(TB_LinkerSymbol));
    *s = (TB_LinkerSymbol){ .name = { (const uint8_t*) name, len }, .tag = TB_LINKER_SYMBOL_NORMAL };
    return tb_linker_symbol_insert(l, s, true);
}

void tb_linker_symbol_weak(TB_Linker* l, TB_LinkerSymbol* sym, TB_LinkerSymbol* alt) {
    log_debug("WEAK %.*s", (int) sym->name.length, sym->name.data);

    // there's two symbol types which
    assert(sym->flags & TB_LINKER_SYMBOL_GLOBAL);
    if (sym->tag == TB_LINKER_SYMBOL_UNKNOWN || sym->tag == TB_LINKER_SYMBOL_LAZY) {
        TB_LinkerSymbol* old = atomic_load_explicit(&sym->weak_alt, memory_order_acquire);
        if (old == NULL && atomic_compare_exchange_strong(&sym->weak_alt, &old, alt)) {
            return;
        }

        // error if it's not what we wanted because that means there's two weak alts
        if (old != alt) {
            // TODO(NeGate): write a good error plz
            // abort();
        }
    }
}

static const char* tag_name(int tag) {
    switch (tag) {
        case TB_LINKER_SYMBOL_UNKNOWN: return "unknown";
        case TB_LINKER_SYMBOL_COMDAT: return "comdat";
        case TB_LINKER_SYMBOL_NORMAL: return "normal";
        case TB_LINKER_SYMBOL_LAZY: return "lazy";
        case TB_LINKER_SYMBOL_IMPORT: return "import";
        case TB_LINKER_SYMBOL_TB: return "tb";
        case TB_LINKER_SYMBOL_THUNK: return "thunk";
        case TB_LINKER_SYMBOL_ABSOLUTE: return "absolute";
        case TB_LINKER_SYMBOL_IMAGEBASE: return "imagebase";
        default: return "???";
    }
}

// returns true if A > B
static bool tb_linker_symbol_merge(TB_Linker* l, TB_LinkerSymbol* a, TB_LinkerSymbol* b) {
    // if (a->tag == TB_LINKER_SYMBOL_LAZY && b->tag == TB_LINKER_SYMBOL_LAZY) {
    if (0) {
        printf("M %s %s ", tag_name(a->tag), tag_name(b->tag));
        /* print_name(a->name);
        printf(" ");
        print_name(a->lazy.lib->header.name);
        printf(", ");
        print_name(b->lazy.lib->header.name); */
        printf("\n");
    }

    if (a->tag == b->tag) {
        switch (a->tag) {
            case TB_LINKER_SYMBOL_UNKNOWN:
            case TB_LINKER_SYMBOL_THUNK:
            case TB_LINKER_SYMBOL_LAZY: {
                // just take the earlier symbol, this might count as a duplicate sym error ngl
                return false;
            }

            case TB_LINKER_SYMBOL_IMPORT: {
                // pick the smaller ordinal
                return a->import.ordinal < b->import.ordinal;
            }

            // symbol collision if we're overriding something that's
            // not a forward ref.
            case TB_LINKER_SYMBOL_NORMAL: {
                bool a_in_lib = a->flags & TB_LINKER_SYMBOL_ARCHIVE;
                bool b_in_lib = b->flags & TB_LINKER_SYMBOL_ARCHIVE;
                if (!a_in_lib && !b_in_lib) {
                    mtx_lock(&l->lock);
                    printf("\x1b[31merror\x1b[0m: symbol collision: %.*s\n", (int) b->name.length, b->name.data);
                    printf("  old: "); print_name(a->normal.piece->obj->name); if (a->normal.piece->obj->parent) {
                        printf("(");
                        print_name(a->normal.piece->obj->parent->name);
                        printf(")");
                    } printf("\n");
                    printf("  new: "); print_name(b->normal.piece->obj->name); if (b->normal.piece->obj->parent) {
                        printf("(");
                        print_name(b->normal.piece->obj->parent->name);
                        printf(")");
                    } printf("\n");
                    mtx_unlock(&l->lock);
                    return false;
                }
                return a_in_lib < b_in_lib;
            }

            // COMDAT, we need to decide which of these lives but for now we don't care.
            case TB_LINKER_SYMBOL_COMDAT: {
                /* uint64_t old_order = a->tag == TB_LINKER_SYMBOL_NORMAL ? a->normal.order : 0;
                uint64_t sym_order = b->tag == TB_LINKER_SYMBOL_NORMAL ? b->normal.order : 0;
                return old_order > sym_order;*/
                return false;
            }

            default: assert(0 && "TODO");
        }
    }

    // if one side is defined, we'll use that.
    //
    // keep the old symbol since we've triggered the move by the transition
    // by keeping the old symbol we guarentee that a symbol which is LAZY or
    // UNDEF first is never replaced by the respective copy (thus keeping the
    // logic of assigning a weak sym a lot simpler).
    if (a->tag == TB_LINKER_SYMBOL_UNKNOWN && b->tag == TB_LINKER_SYMBOL_LAZY) {
        tb_linker_lazy_resolve(l, b);
        return true;
    } else if (a->tag == TB_LINKER_SYMBOL_LAZY && b->tag == TB_LINKER_SYMBOL_UNKNOWN) {
        tb_linker_lazy_resolve(l, a);
        return false;
    }

    return a->tag < b->tag;
}

void tb_linker_lazy_resolve(TB_Linker* l, TB_LinkerSymbol* sym) {
    #if 0
    TB_LinkerArchive* lib = sym->lazy.lib;
    uint32_t offset = sym->lazy.offset;

    // create object file, we don't know the name
    // of it just yet but that'll be filled in soon.
    TB_LinkerObject* obj = tb_linker_moar_mem(sizeof(TB_LinkerObject));
    *obj = (TB_LinkerObject){
        .linker = l,
        .time   = lib->header.time + offset,
        .parent = &lib->header,
        .file = lib->header.file,
        .offset = offset,
    };

    TB_LinkerObject* k = objhs_intern(&l->objects, obj);
    if (k != obj) {
        tb_linker_free_mem(k, sizeof(TB_LinkerObject));
        // cuikperf_region_end();
        return;
    }

    cuikperf_region_start("lazy resolve", NULL);
    log_info("Load object file at %d:%zu (for %.*s)", lib->header.file->fd, offset, (int) sym->name.length, sym->name.data);
    tb_linker_issue_prefetch(obj->linker, obj);
    cuikperf_region_end();
    #endif
}

// if owned is true, the sym can be deleted if it's not inserted
TB_LinkerSymbol* tb_linker_symbol_insert(TB_Linker* l, TB_LinkerSymbol* new_sym, bool owned) {
    TB_LinkerSymbol* sym = new_sym;
    sym->flags |= TB_LINKER_SYMBOL_GLOBAL;

    // printf("%.*s    %"PRIx32"\n", (int) sym->name.length, sym->name.data, tb__murmur3_32(sym->name.data, sym->name.length) & 65535);

    #if 0 // For debugging
    static const char sss[] = "$stateUnwindMap$?catch$0@?0???2@YAPEAX_KW4align_val_t@std@@AEBUnothrow_t@1@@Z@4HA";
    if (sym->name.length == sizeof(sss)-1 && memcmp((const char*) sym->name.data, sss, sizeof(sss)-1) == 0) {
        mtx_lock(&l->lock);
        printf("INSERT %.*s (%s)", (int) sym->name.length, sym->name.data, tag_name(sym->tag));

        TB_LinkerObject* obj = NULL;
        if (sym->tag == TB_LINKER_SYMBOL_NORMAL) {
            obj = sym->normal.piece->obj;
        } else if (sym->tag == TB_LINKER_SYMBOL_LAZY) {
            obj = &sym->lazy.lib->header;
        } else if (sym->tag == TB_LINKER_SYMBOL_IMPORT) {
            printf(" I%d", sym->import.ordinal);
        }

        if (obj) {
            printf(" (");
            print_name(obj->name);
            if (obj->parent) {
                printf(" : ");
                print_name(obj->parent->name);
            }
            printf(")");
        }
        printf("\n");
        mtx_unlock(&l->lock);
    }
    #endif

    // cuikperf_region_start("S", NULL);
    TB_LinkerSymbol* old;
    NBHM_Tx tx = symhs_tx_begin(&l->symbols, new_sym, false);
    do {
        // if the merge is false, meaning our new symbol is
        // ordered before the current one, we don't need to
        // commit anything.
        old = nbhm_tx_val(&tx);
        assert(old != new_sym);

        if (old != NULL && !tb_linker_symbol_merge(l, old, new_sym)) {
            sym = old;
            break;
        }

        if (old != NULL) {
            // Concurrent union-find to speed up later lookups, now we
            // know that old < new_sym.
            TB_LinkerSymbol* old_root = old->root;
            if (old_root == NULL) {
                atomic_compare_exchange_strong(&old->root, &old_root, new_sym);
            }
        }
    } while (!symhs_tx_commit(&tx, new_sym));
    symhs_tx_end(&l->symbols);
    // cuikperf_region_end();

    // I think all calls have the "owned" as true? check that out later and maybe
    // decide we don't need it
    if (owned && tx.k != new_sym && sym != new_sym) {
        tb_linker_free_mem(new_sym, sizeof(TB_LinkerSymbol));
    }
    return sym;
}

#ifdef CONFIG_HAS_TB
void tb_linker_append_module_symbols(TB_Linker* l, TB_Module* m) {
    DynArray(TB_ModuleSection) sections = m->sections;

    CUIK_TIMED_BLOCK("apply symbols") {
        dyn_array_for(i, sections) {
            DynArray(TB_FunctionOutput*) funcs = sections[i].funcs;
            DynArray(TB_Global*) globals = sections[i].globals;
            TB_LinkerSectionPiece* piece = sections[i].piece;

            dyn_array_for(i, funcs) {
                const char* name = funcs[i]->parent->super.name;
                TB_LinkerSymbol* s = tb_arena_alloc(&linker_perm_arena, sizeof(TB_LinkerSymbol));
                *s = (TB_LinkerSymbol){
                    .name = { (const uint8_t*) name, strlen(name) },
                    .tag  = TB_LINKER_SYMBOL_TB,
                    .tb   = { piece, &funcs[i]->parent->super }
                };

                if (funcs[i]->linkage != TB_LINKAGE_PRIVATE) {
                    s = tb_linker_symbol_insert(l, s, true);
                }

                funcs[i]->parent->super.address = s;
            }

            dyn_array_for(i, globals) {
                const char* name  = globals[i]->super.name;
                TB_LinkerSymbol* s = tb_arena_alloc(&linker_perm_arena, sizeof(TB_LinkerSymbol));
                *s = (TB_LinkerSymbol){
                    .name = { (const uint8_t*) name, strlen(name) },
                    .tag  = TB_LINKER_SYMBOL_TB,
                    .tb   = { piece, &globals[i]->super }
                };

                if (globals[i]->super.linkage != TB_LINKAGE_PRIVATE) {
                    s = tb_linker_symbol_insert(l, s, true);
                }
                globals[i]->super.address = s;
            }
        }
    }
}
#endif

static TB_Slice as_filename(TB_Slice s) {
    size_t last = 0;
    FOR_N(i, 0, s.length) {
        if (s.data[i] == '/' || s.data[i] == '\\') {
            last = i+1;
        }
    }

    return (TB_Slice){ s.data + last, s.length - last };
}

static int compare_linker_sections(const void* a, const void* b) {
    const TB_LinkerSection* sec_a = *(const TB_LinkerSection**) a;
    const TB_LinkerSection* sec_b = *(const TB_LinkerSection**) b;

    size_t len = TB_MIN(sec_a->name.length, sec_b->name.length);
    FOR_N(i, 0, len) {
        int c = sec_a->name.data[i] - sec_b->name.data[i];
        if (c != 0) { return c; }
    }

    if (sec_a->name.length < sec_b->name.length) { return -1; }
    if (sec_a->name.length > sec_b->name.length) { return  1; }
    return 0;
}

static int compare_linker_pieces(const void* a, const void* b) {
    const TB_LinkerSectionPiece* sec_a = *(const TB_LinkerSectionPiece**) a;
    const TB_LinkerSectionPiece* sec_b = *(const TB_LinkerSectionPiece**) b;

    if (sec_a->obj->time != sec_b->obj->time) {
        return sec_a->obj->time < sec_b->obj->time ? -1 : 1;
    }

    if (sec_a->order != sec_b->order) {
        return sec_a->order < sec_b->order ? -1 : 1;
    }

    return 0;
}

static void tb_linker_sort_section(TPool* pool, void** args) {
    TB_Linker* l = args[0];
    TB_LinkerSection* s = args[1];
    cuikperf_region_start2("sort", s->name.length, (const char*) s->name.data);

    size_t piece_count = s->piece_count;

    ////////////////////////////////
    // Sort sections
    ////////////////////////////////
    // convert into array
    DynArray(TB_LinkerSectionPiece*) array_form = dyn_array_create(TB_LinkerSectionPiece*, piece_count);
    CUIK_TIMED_BLOCK("convert to array") {
        TB_LinkerSectionPiece* p = atomic_load_explicit(&s->list, memory_order_relaxed);
        for (; p != NULL; p = atomic_load_explicit(&p->next, memory_order_relaxed)) {
            if (p->size != 0 && (p->flags & TB_LINKER_PIECE_LIVE)) {
                dyn_array_put(array_form, p);
            }
        }

        // printf("%.*s: %zu -> %zu\n", (int) s->name.length, s->name.data, piece_count, dyn_array_length(array_form));
    }

    if (dyn_array_length(array_form) == 0) {
        dyn_array_destroy(array_form);
        s->generic_flags |= TB_LINKER_SECTION_DISCARD;
        goto done;
    }

    // sort
    CUIK_TIMED_BLOCK("sort section") {
        qsort(array_form, dyn_array_length(array_form), sizeof(TB_LinkerSectionPiece*), compare_linker_pieces);
    }

    // convert back into linked list
    CUIK_TIMED_BLOCK("convert into list") {
        // bool log = s->name.length > 3 && s->name.data[1] == 'C' && s->name.data[2] == 'R';
        // if (log) printf("\nSECTION %.*s\n", (int) s->name.length, s->name.data);

        size_t offset = 0;
        TB_LinkerSectionPiece* prev = NULL;
        dyn_array_for(j, array_form) {
            size_t mask = (1u << array_form[j]->align_log2) - 1;
            size_t next = (offset + mask) & ~mask;
            if (j > 0) {
                array_form[j - 1]->size += next - offset;
            }
            offset = next;

            // if (log) printf("  PIECE %06zx %06zx (align=%06x)\n", offset, array_form[j]->size, (1u << array_form[j]->align_log2));

            array_form[j]->offset = offset;
            offset += array_form[j]->size;
            prev = array_form[j];
        }

        s->size = offset;
        s->list = NULL;
        s->piece_count = 0xCAFEBABE;
        s->pieces = array_form;

        // log_debug("Section %.*s: %zu pieces with %zu bytes", (int) s->name.length, s->name.data, piece_count, offset);
    }

    done:
    cuikperf_region_end();
    tb_linker_job_done(l);
}

// static _Atomic int enqueued, dealt;
bool tb_linker_layout(TB_Linker* l) {
    // printf("JOB %d %d\n", enqueued, dealt);

    namehs_resize_barrier(&l->unresolved_symbols);
    if (nbhs_count(&l->unresolved_symbols) > 0) {
        NBHS_FOR(e, &l->unresolved_symbols) {
            TB_Slice* sym_name = e.k;
            printf("\x1b[31merror\x1b[0m: unresolved external: %.*s\n", (int) sym_name->length, sym_name->data);

            #if 0
            size_t i = 0;
            for (; u && i < 5; u = u->next, i++) {
                // walk input stack
                TB_LinkerInputHandle curr = u->reloc;
                printf("  in ");

                int depth = 0;
                while (curr != 0) {
                    TB_LinkerInput* input = &l->inputs[curr];

                    depth++;
                    if (depth) {
                        printf("(");
                    }

                    if (input->tag == TB_LINKER_INPUT_MODULE) {
                        printf("<tb-module %p>\n", input->module);
                    } else {
                        TB_Slice obj_name = as_filename(input->name);
                        printf("%.*s", (int) obj_name.length, obj_name.data);
                    }

                    curr = input->parent;
                }

                while (depth--) printf(")");
                printf("\n");
            }

            if (u) {
                // count the rest
                while (u) u = u->next, i++;

                printf("  ...and %zu more...\n", i - 5);
            }
            printf("\n");
            #endif
        }

        return false;
    }

    DynArray(TB_LinkerSection*) sections = NULL;
    CUIK_TIMED_BLOCK("sort section pieces") {
        size_t num = 0;
        NBHS_FOR(e, &l->sections) {
            TB_LinkerSection* s = e.k;
            if ((s->generic_flags & TB_LINKER_SECTION_DISCARD) || s->piece_count == 0) {
                continue;
            }

            void* args[2] = { l, s };
            l->jobs.count += 1;
            if (l->jobs.pool != NULL && tpool_num_threads(l->jobs.pool) > 1) {
                tpool_add_task2(l->jobs.pool, false, tb_linker_sort_section, 2, args);
            } else {
                tb_linker_sort_section(l->jobs.pool, args);
            }
            dyn_array_put(sections, s);
        }

        for (size_t i = 0; i < dyn_array_length(sections);) {
            if (sections[i]->generic_flags & TB_LINKER_SECTION_DISCARD) {
                dyn_array_remove(sections, i);
            } else {
                i += 1;
            }
        }
    }

    cuikperf_region_start("sort sections", NULL);
    qsort(sections, dyn_array_length(sections), sizeof(TB_LinkerSection*), compare_linker_sections);
    l->sections_arr = sections;
    cuikperf_region_end();

    cuikperf_region_start("wait for sort", NULL);
    tpool_wait_for_jobs(l->jobs.pool, &l->jobs.done, &l->jobs.count);
    cuikperf_region_end();

    // get or add linker segment
    DynArray(TB_LinkerSegment*) segments = NULL;
    dyn_array_for(i, sections) {
        TB_Slice name = sections[i]->name;

        // sections with the same name before the dollar sign will be combined.
        int dollar = find_char(name, '$');
        if (dollar < name.length) {
            name.length = dollar;
        }

        size_t j = 0, segment_count = dyn_array_length(segments);
        for (; j < segment_count; j++) {
            if (segments[j]->name.length == name.length && memcmp(segments[j]->name.data, name.data, name.length) == 0) {
                break;
            }
        }

        TB_LinkerSegment* segment;
        if (j == segment_count) {
            segment = tb_arena_alloc(&linker_perm_arena, sizeof(TB_LinkerSegment));
            *segment = (TB_LinkerSegment){
                .name   = name,
                .number = segment_count,
                .flags  = sections[i]->flags,
            };
            dyn_array_put(segments, segment);
        } else {
            segment = segments[j];
            segment->flags  = sections[i]->flags;
        }

        sections[i]->segment = segment;
        dyn_array_put(segment->sections, sections[i]);
    }

    // sort sections inside the segment
    dyn_array_for(i, segments) {
        qsort(segments[i]->sections, dyn_array_length(segments[i]->sections), sizeof(TB_LinkerSection*), compare_linker_sections);

        // layout offsets next to each other in the segment
        size_t offset = 0;
        dyn_array_for(j, segments[i]->sections) {
            TB_LinkerSection* sec = segments[i]->sections[j];

            /*TB_ASSERT(dyn_array_length(sec->pieces) > 0);
            size_t first_align_log2 = sec->pieces[0]->align_log2;

            size_t mask = (1u << first_align_log2) - 1;
            size_t next = (offset + mask) & ~mask;
            if (j > 0 && offset != next) {
            // add padding to the end of the section
            TB_LinkerSection* prev = segments[i]->sections[j - 1];
            TB_ASSERT(prev->offset + prev->size == offset);

            size_t pad = next - offset;

            prev->pieces[dyn_array_length(prev->pieces) - 1]->size += pad;
            prev->size += pad;
            }*/

            sec->offset = offset;
            offset += sec->size;
        }
        segments[i]->size = offset;
    }
    l->segments = segments;

    return true;
}

////////////////////////////////
// Mark phase
////////////////////////////////
TB_LinkerSymbol* tb__linker_module_find_reloc_target(TB_Linker* l, TB_LinkerSectionPiece* p, void* reloc_ptr, size_t i) {
    const TB_LinkerReloc* relocs = reloc_ptr;
    return tb_linker_root_symbol(l, relocs[i].target);
}

static bool tb_linker_is_piece_leaf(TB_LinkerSectionPiece* p) {
    return p->reloc_count == 0 && dyn_array_length(p->assoc) == 0 && p->obj->module == NULL;
}

bool tb_linker_mark_piece(TB_Linker* l, TB_LinkerSectionPiece* p) {
    if (p->size == 0 || (p->parent->generic_flags & TB_LINKER_SECTION_DISCARD)) {
        return false;
    }

    TB_LinkerPieceFlags old_flags = atomic_fetch_or(&p->flags, TB_LINKER_PIECE_LIVE);
    return (old_flags & TB_LINKER_PIECE_LIVE) == 0;
}

// returns non-NULL if we marked it
TB_LinkerSectionPiece* tb_linker_mark_symbol(TB_Linker* l, TB_LinkerSymbol* sym) {
    if (sym->tag == TB_LINKER_SYMBOL_UNKNOWN || sym->tag == TB_LINKER_SYMBOL_LAZY) {
        TB_LinkerSymbol* alt = tb_linker_root_symbol(l, atomic_load_explicit(&sym->weak_alt, memory_order_relaxed));
        if (alt && alt->tag != TB_LINKER_SYMBOL_UNKNOWN && alt->tag != TB_LINKER_SYMBOL_LAZY) {
            // we could make this the leader to path compress
            sym = alt;
        } else {
            namehs_intern(&l->unresolved_symbols, &sym->name);
            return false;
        }
    }

    switch (sym->tag) {
        case TB_LINKER_SYMBOL_IMPORT:
        case TB_LINKER_SYMBOL_THUNK:
        {
            TB_LinkerSymbol* imp_sym = sym;
            if (sym->tag == TB_LINKER_SYMBOL_THUNK) {
                imp_sym = sym->thunk;
            }

            // gotta mark the import sym to avoid duplicates
            TB_LinkerSymbolFlags old_flags = atomic_fetch_or(&imp_sym->flags, TB_LINKER_SYMBOL_USED);
            if (old_flags & TB_LINKER_SYMBOL_USED) {
                return NULL;
            }

            // TODO(NeGate): consider a concurrent data structure here to avoid
            // slamming this lock...
            cuikperf_region_start2("import", imp_sym->name.length, (const char*) imp_sym->name.data);
            ImportTable* imp_table = imp_sym->import.table;
            mtx_lock(&imp_table->lock);
            if (imp_table == NULL) {
                imp_table->thunks = dyn_array_create(TB_LinkerSymbol*, 256);
            }
            dyn_array_put(imp_table->thunks, imp_sym);
            mtx_unlock(&imp_table->lock);
            cuikperf_region_end();
            return NULL;
        }

        // Accept
        case TB_LINKER_SYMBOL_COMDAT:
        case TB_LINKER_SYMBOL_NORMAL:
        case TB_LINKER_SYMBOL_TB: {
            TB_LinkerSymbolFlags old_flags = atomic_fetch_or(&sym->flags, TB_LINKER_SYMBOL_USED);
            if (old_flags & TB_LINKER_SYMBOL_USED) {
                return NULL;
            }

            return sym->normal.piece;
        }

        default:
        return NULL;
    }
}

enum {
    RELOC_ALIGNMENT = 16*1024,
};

enum {
    MARK_STACK_MAX = 8,
    RELOC_MUNCH_SIZE = 4096,
};

typedef struct {
    TB_LinkerSectionPiece* p;
    int i, limit;
    int assoc_i, assoc_limit;

    // tracking the streaming reads of relocs
    size_t tail;
} MarkEntry;

typedef struct {
    int top;
    MarkEntry entries[MARK_STACK_MAX];
} MarkJob;

static bool tb_linker_mark_job(TB_Linker* l, BCache_Job* job, void* arg);

// doesn't change the mark stuff, you need to check that earlier. this
// only handles offloading a mark job to another worker.
_Atomic int track_d;
static void tb_linker_enqueue_piece(TB_Linker* l, TB_LinkerSectionPiece* p) {
    BCache_Job* job = tb_linker_job_new(l, p->obj->file, tb_linker_mark_job, p, sizeof(MarkJob));
    // track_d++;

    MarkJob* ctx = (MarkJob*) job->extra;
    ctx->entries[ctx->top++] = (MarkEntry){ p, 0, p->reloc_count, 0, dyn_array_length(p->assoc) };

    // Requeue task as high-priority
    /*if (p->reloc_size != 0 && !tpool_is_high_io_load(l->jobs.pool)) {
    size_t base  = p->reloc_pos & -RELOC_ALIGNMENT;
    size_t limit = (p->reloc_pos + p->reloc_size + RELOC_ALIGNMENT - 1) & -RELOC_ALIGNMENT;
    if (limit > p->obj->file->size) {
    limit = p->obj->file->size;
    }
    tb_linker_job_prefetch(l, p->obj->file, base, limit - base);
    }*/

    void* args[2] = { l, job };
    tpool_add_task2(l->jobs.pool, true, bcache_job_forward, 2, args);
}

static void tb_linker_mark_visit_sync(MarkJob* ctx, TB_Linker* l, TB_LinkerSectionPiece* p);
static bool tb_linker_mark_push(MarkJob* ctx, TB_Linker* l, TB_LinkerSectionPiece* p) {
    if (p != NULL && tb_linker_mark_piece(l, p) && !tb_linker_is_piece_leaf(p)) {
        // To avoid placing too many tiny jobs on the workpool, we'll try
        // to use a private worklist for a tiny amount of the pieces and
        // if we overflow it then we'll push things out.
        if (ctx->top < MARK_STACK_MAX) {
            ctx->entries[ctx->top++] = (MarkEntry){ p, 0, p->reloc_count, 0, dyn_array_length(p->assoc) };
            return true;
        }

        BCache_Job* job = tb_linker_job_new(l, p->obj->file, tb_linker_mark_job, p, sizeof(MarkJob));
        MarkJob* kid_ctx = (MarkJob*) job->extra;
        kid_ctx->entries[kid_ctx->top++] = (MarkEntry){ p, 0, p->reloc_count, 0, dyn_array_length(p->assoc) };
        // track_d++;

        void* args[2] = { l, job };
        tpool_add_task2(l->jobs.pool, true, bcache_job_forward, 2, args);
    }
    return false;
}

static void tb_linker_mark_visit_sync(MarkJob* ctx, TB_Linker* l, TB_LinkerSectionPiece* p) {
    if (!p->obj->live) {
        atomic_store_explicit(&p->obj->live, true, memory_order_relaxed);
    }

    // mark module content
    if (p->obj->module && !p->obj->module->visited) {
        p->obj->module->visited = true;

        #ifdef CONFIG_HAS_TB
        TB_Module* m = p->obj->module;
        dyn_array_for(i, m->sections) {
            tb_linker_mark_push(ctx, l, m->sections[i].piece);
        }
        #endif

        // associate TB externals with linker symbols
        FOR_N(i, 0, m->exports.count) {
            if (&m->exports.data[i]->super == m->chkstk_extern && m->uses_chkstk == 0) {
                continue;
            }

            TB_External* ext = m->exports.data[i];
            TB_LinkerSymbol* sym = tb_linker_find_symbol2(l, ext->super.name);

            // HACK(NeGate): this isn't currently atomic... it'll work by
            // shear bs
            if (ext->super.address == NULL) {
                ext->super.address = sym;
            }

            if (tb_linker_mark_symbol(l, sym)) {
                TB_LinkerSectionPiece* p = tb_linker_get_piece(l, sym);
                tb_linker_mark_push(ctx, l, p);
            }
        }
    }
}

static bool tb_linker_mark_job(TB_Linker* l, BCache_Job* job, void* arg) {
    MarkJob* ctx = (MarkJob*) job->extra;

    char buf[20];
    snprintf(buf, 20, "%d", job->id);
    cuikperf_region_start("visit", buf);

    while (ctx->top > 0) retry: {
        MarkEntry* entry = &ctx->entries[ctx->top - 1];
        TB_LinkerSectionPiece* p = entry->p;

        snprintf(buf, 20, "%p", p);
        cuikperf_region_start("chunk", buf);

        #ifdef CONFIG_HAS_TB
        RelocTarget find_reloc_target = p->obj && p->obj->module ? tb__linker_module_find_reloc_target : l->vtbl.find_reloc_target;
        #else
        RelocTarget find_reloc_target = l->vtbl.find_reloc_target;
        #endif

        // Mostly marking things which don't need read requests
        tb_linker_mark_visit_sync(ctx, l, p);

        assert(p->obj != NULL);
        assert(p->reloc_count == 0);

        // Walking the relocation tables is an interruptable job because it's
        // so I/O heavy.
        size_t kid_i = entry->i;
        size_t tail  = entry->tail;
        size_t limit = entry->limit;

        void* relocs = &p->obj->file->raw_map[p->reloc_pos];
        size_t reloc_entry_size = sizeof(COFF_ImageReloc);
        size_t reloc_size = limit * reloc_entry_size;

        // Wait for relocation table to appear, maybe we wanna split this read...
        if (1 && tail != limit) {
            size_t base = p->reloc_pos & -RELOC_ALIGNMENT;
            size_t end  = (p->reloc_pos + reloc_size + RELOC_ALIGNMENT - 1) & -RELOC_ALIGNMENT;
            if (end > p->obj->file->size) {
                end = p->obj->file->size;
            }
            entry->tail = tail = limit;

            cuikperf_region_end();
            tb_linker_job_file(job, p->obj->file);
            if (!tb_linker_job_read_FAST(l, job, base, end - base, NULL)) {
                cuikperf_region_end();
                return false;
            }
            cuikperf_region_start("chunk", buf);
        }

        while (kid_i < limit) {
            // Refill
            if (0 && tail < limit && kid_i + RELOC_MUNCH_SIZE >= entry->tail) {
                tail = kid_i + RELOC_MUNCH_SIZE;
                if (tail > limit) {
                    tail = limit;
                }

                // Writeback
                entry->i = kid_i;
                entry->tail = tail;

                size_t offset = p->reloc_pos + kid_i*reloc_entry_size;
                size_t size   = (tail - kid_i)*reloc_entry_size;

                cuikperf_region_end();
                tb_linker_job_file(job, p->obj->file);
                if (!tb_linker_job_read_FAST(l, job, offset, size, NULL)) {
                    cuikperf_region_end();
                    return false;
                }
                cuikperf_region_start("chunk", buf);
            }

            // Batch processing
            while (kid_i < tail) {
                TB_LinkerSymbol* sym = find_reloc_target(l, p, relocs, kid_i++);
                TB_LinkerSectionPiece* sym_piece = tb_linker_mark_symbol(l, sym);
                if (sym_piece != NULL && p != sym_piece && tb_linker_mark_push(ctx, l, sym_piece)) {
                    entry->i = kid_i;
                    cuikperf_region_end();
                    goto retry;
                }
            }
        }
        entry->i = kid_i;
        cuikperf_region_end();

        if (entry->assoc_i < entry->assoc_limit) {
            cuikperf_region_start("assoc", NULL);
            while (entry->assoc_i < entry->assoc_limit) {
                size_t kid_i = entry->assoc_i++;
                if (tb_linker_mark_push(ctx, l, p->assoc[kid_i])) {
                    cuikperf_region_end();
                    goto retry;
                }
            }
            cuikperf_region_end();
        }

        // pop entry
        ctx->top -= 1;
    }

    cuikperf_region_end();
    return true;
}

void tb_linker_push_named(TB_Linker* l, const char* name) {
    TB_LinkerSymbol* sym = tb_linker_find_symbol2(l, name);
    TB_LinkerSectionPiece* p = tb_linker_get_piece(l, sym);
    if (sym && tb_linker_mark_symbol(l, sym) && !tb_linker_is_piece_leaf(p)) {
        tb_linker_enqueue_piece(l, p);
    }
}

void tb_linker_mark_section(TPool* pool, void** args) {
    TB_Linker* l = args[0];
    TB_LinkerSection* s = args[1];

    cuikperf_region_start("section scan", NULL);
    tb_linker_worker_init(l);

    TB_LinkerSectionPiece* p = atomic_load_explicit(&s->list, memory_order_relaxed);
    for (; p != NULL; p = atomic_load_explicit(&p->next, memory_order_relaxed)) {
        if ((p->flags & TB_LINKER_PIECE_COMDAT) == 0 &&
            tb_linker_mark_piece(l, p) &&
            !tb_linker_is_piece_leaf(p)) {
            tb_linker_enqueue_piece(l, p);
        }
    }

    cuikperf_region_end();
    tb_linker_job_done(l);
}

void tb_linker_mark_live(TB_Linker* l) {
    tb_linker_push_named(l, l->entrypoint);

    // mark all non-COMDAT pieces as live
    cuikperf_region_start("root scan", NULL);

    #define MATCH(str) (s->name.length == sizeof(str)-1 && memcmp(s->name.data, str, s->name.length) == 0)
    NBHS_FOR(e, &l->sections) {
        TB_LinkerSection* s = e.k;
        if (s->generic_flags & TB_LINKER_SECTION_DISCARD) { continue; }

        // we don't consider .debug as roots because codeview is compiled into the PDB
        if (MATCH(".debug") || MATCH(".gfids$y") || MATCH(".gehcont$y")) {
            continue;
        }

        // broadcast
        l->jobs.count += 1;
        void* args[3] = { l, s };
        tpool_add_task2(l->jobs.pool, false, tb_linker_mark_section, 2, args);
    }
    #undef MATCH
    cuikperf_region_end();

    #if CUIK_ALLOW_THREADS
    cuikperf_region_start("wait for scan", NULL);
    tpool_wait_for_jobs(l->jobs.pool, &l->jobs.done, &l->jobs.count);
    cuikperf_region_end();
    #else
    abort();
    #endif
}

////////////////////////////////
// Exporting
////////////////////////////////
enum {
    EXPORT_BROADCAST_BATCH = 128,
    EXPORT_CHUNK_SIZE = 64*1024,
};

// just run whatever reloc function from the spec
static int32_t resolve_reloc(TB_LinkerSymbol* sym, TB_ObjectRelocType type, uint64_t source_pos, uint64_t target_rva, int addend) {
    switch (type) {
        case TB_OBJECT_RELOC_ADDR32NB:
        return target_rva;

        case TB_OBJECT_RELOC_SECTION:
        if (sym->tag == TB_LINKER_SYMBOL_IMAGEBASE || sym->tag == TB_LINKER_SYMBOL_ABSOLUTE) {
            return 0;
        } else {
            return sym->normal.piece->parent->segment->number;
        }

        case TB_OBJECT_RELOC_SECREL:
        if (sym->tag == TB_LINKER_SYMBOL_IMAGEBASE || sym->tag == TB_LINKER_SYMBOL_ABSOLUTE) {
            return 0;
        } else {
            // return sym->normal.piece->parent->offset + sym->normal.piece->offset + sym->normal.secrel;
            return sym->normal.piece->offset + sym->normal.secrel;
        }

        case TB_OBJECT_RELOC_REL32:
        return (target_rva + addend) - source_pos;

        default:
        tb_todo();
    }
}

void tb__linker_module_parse_reloc(TB_Linker* l, TB_LinkerSectionPiece* p, void* reloc_ptr, size_t reloc_i, TB_LinkerReloc* out_reloc) {
    const TB_LinkerReloc* relocs = reloc_ptr;
    *out_reloc = relocs[reloc_i];
}

size_t tb_linker_apply_reloc(TB_Linker* l, TB_LinkerSectionPiece* p, uint8_t* out, uint32_t section_rva, uint32_t trampoline_rva, size_t reloc_i, size_t head, size_t tail) {
    #ifdef CONFIG_HAS_TB
    RelocParser parse_reloc = p->obj && p->obj->module ? tb__linker_module_parse_reloc : l->vtbl.parse_reloc;
    #else
    RelocParser parse_reloc = l->vtbl.parse_reloc;
    #endif

    void* relocs = &p->obj->file->raw_map[p->reloc_pos];
    size_t reloc_len = p->reloc_count;
    while (reloc_i < reloc_len) {
        TB_LinkerReloc rel;
        parse_reloc(l, p, relocs, reloc_i, &rel);

        int rel_size = rel.type == TB_OBJECT_RELOC_ADDR64 ? 8 : 4;

        // we only apply if it's not hanging off the right edge, if that's
        // the case we've fully loaded the memory we're overlaying.
        int dst_pos = rel.src_offset - head;
        if (rel.src_offset + rel_size > tail) {
            break;
        }

        // by this point, we've fully resolved the relocation
        TB_LinkerSymbol* sym = tb_linker_root_symbol(l, rel.target);
        if (sym->tag == TB_LINKER_SYMBOL_UNKNOWN || sym->tag == TB_LINKER_SYMBOL_LAZY) {
            TB_LinkerSymbol* alt = tb_linker_root_symbol(l, atomic_load_explicit(&sym->weak_alt, memory_order_relaxed));
            if (alt && alt->tag != TB_LINKER_SYMBOL_UNKNOWN && alt->tag != TB_LINKER_SYMBOL_LAZY) {
                sym = alt;
            }
        }
        TB_ASSERT(sym && sym->tag != TB_LINKER_SYMBOL_UNKNOWN && sym->tag != TB_LINKER_SYMBOL_LAZY);
        uint64_t src_rva = section_rva + p->offset + rel.src_offset;

        // resolve source location
        uint64_t target_rva = 0;
        if (sym->tag == TB_LINKER_SYMBOL_IMAGEBASE) {
            target_rva = 0;
        } else if (sym->tag == TB_LINKER_SYMBOL_IMPORT) {
            target_rva = l->iat_pos + (sym->import.thunk_id * 8);
        } else if (sym->tag == TB_LINKER_SYMBOL_THUNK) {
            TB_LinkerSymbol* import_sym = sym->thunk;
            target_rva = trampoline_rva + import_sym->import.ds_address;
        } else {
            target_rva = tb__get_symbol_rva(sym);
        }

        // printf("RELOC S=%#zx T=%#zx, A=%d (%.*s)\n", src_rva, target_rva, rel.addend, (int) sym->name.length, sym->name.data);
        if (rel.type == TB_OBJECT_RELOC_ADDR64) {
            if (sym->tag != TB_LINKER_SYMBOL_ABSOLUTE) {
                target_rva += 0x140000000;
            }

            // we write out the fake VA and the base relocs will fix it up
            int64_t* dst = (int64_t*) &out[dst_pos];
            *dst += target_rva;
        } else {
            int32_t* dst = (int32_t*) &out[dst_pos];
            *dst += resolve_reloc(sym, rel.type, src_rva, target_rva, rel.addend);
        }
        reloc_i += 1;
    }
    return reloc_i;
}

// has_zero is when we know the output buffer is already zeroed
static void tb_linker_export_piece(TB_Linker* l, TB_LinkerSectionPiece* p, uint8_t* out, bool has_zero) {
    size_t section_rva = tb_linker_section_rva(p->parent);
    size_t buffer_size = 0;

    if (p->kind == PIECE_BUFFER) {
        buffer_size = p->buf_size;
        memcpy(out, p->buf, p->buf_size);
    } else if (p->kind == PIECE_FILE) {
        // grab from cache
        buffer_size = p->file_size;
        TB_LinkerObject* obj = p->obj;
        memcpy(out, &obj->file->raw_map[p->file_offset], p->file_size);
    }

    // zero the remaining space (or CC if it's code)
    int b = (p->flags & TB_LINKER_PIECE_CODE) ? 0xCC : 0;
    if (p->size > buffer_size && (!has_zero || b != 0)) {
        memset(&out[buffer_size], b, p->size - buffer_size);
    }

    if (p->reloc_count > 0) CUIK_TIMED_BLOCK("reloc") {
        tb_linker_apply_reloc(l, p, out, section_rva, l->trampoline_rva, 0, 0, p->size);
    }
}

typedef struct {
    TB_LinkerSection* section;

    // which portion of the section
    int i, limit;

    // How far we've copied within the piece
    int head, tail;

    // How far we've relocated
    int reloc_i;
} ExportJob;

// Another coroutine, this time we chunk section pieces into 64K regions and apply
// relocations as we go. This does assume relocations are sorted which i think is
// gonna be true? if not we should make a cleanup pass that overlaps something else
// we gotta do.
static bool tb_linker_export_job(TB_Linker* l, BCache_Job* job, void* arg) {
    ExportJob* restrict ctx = (ExportJob*) job->extra;
    TB_LinkerSection* section = ctx->section;

    cuikperf_region_start("export", NULL);
    cuikperf_region_start("chunk", NULL);

    for (; ctx->i < ctx->limit; ctx->i += 1) {
        size_t i = ctx->i;
        TB_LinkerSectionPiece* p = section->pieces[i];
        assert(p->flags & TB_LINKER_PIECE_LIVE);

        // Space is already zeros
        if (p->kind == PIECE_BSS) {
            continue;
        }
        assert(p->kind == PIECE_BUFFER || p->kind == PIECE_FILE);

        size_t section_rva = tb_linker_section_rva(p->parent);
        size_t section_file_offset = tb_linker_section_file_pos(p->parent);
        size_t buffer_size = p->kind == PIECE_BUFFER ? p->buf_size : p->file_size;
        uint8_t* out = &l->output[section_file_offset + p->offset];

        if (p->kind == PIECE_FILE) {
            TB_LinkerObject* obj = p->obj;
            size_t head = ctx->head;

            while (head < buffer_size) {
                size_t tail = head + EXPORT_CHUNK_SIZE;
                if (tail > buffer_size) { tail = buffer_size; }

                // Fetch file chunk
                size_t rem = tail - head;
                size_t file_offset = p->file_offset + head;
                if (ctx->tail < tail) {
                    ctx->tail = tail;

                    cuikperf_region_end();
                    tb_linker_job_file(job, obj->file);
                    if (!tb_linker_job_read_FAST(l, job, file_offset, rem, NULL)) {
                        cuikperf_region_end();
                        return false;
                    }
                    cuikperf_region_start("chunk", NULL);
                }

                // Copy from file cache
                memcpy(&out[head], &obj->file->raw_map[file_offset], rem);
                ctx->reloc_i = tb_linker_apply_reloc(l, p, out, section_rva, l->trampoline_rva, ctx->reloc_i, head, tail);
                ctx->head = head = tail;
            }
        } else if (p->kind == PIECE_BUFFER) {
            memcpy(out, p->buf, buffer_size);
        }

        // fill in the padding space, since the mapped output buffer is already
        // zeros we can skip those and only apply the 0xCC to code pieces.
        assert(p->size >= buffer_size);
        size_t rem = p->size - buffer_size;
        if ((p->flags & TB_LINKER_PIECE_CODE) && rem > 0) {
            memset(&out[p->size - rem], 0xCC, rem);
        }

        if (ctx->reloc_i < p->reloc_count) CUIK_TIMED_BLOCK("reloc") {
            ctx->reloc_i = tb_linker_apply_reloc(l, p, out, section_rva, l->trampoline_rva, ctx->reloc_i, ctx->tail, p->size);
        }

        // reset & writeback
        ctx->head = ctx->tail = 0;
        ctx->reloc_i = 0;
    }
    cuikperf_region_end();
    cuikperf_region_end();
    return true;
}

void tb_linker_export_pieces(TB_Linker* l) {
    DynArray(TB_LinkerSection*) sections = l->sections_arr;
    uint8_t* output = l->output;

    #if CUIK_ALLOW_THREADS
    l->jobs.done = 0;
    l->jobs.count = 0;

    if (tpool_num_threads(l->jobs.pool) > 1) {
        // each of the pieces can be exported in parallel
        cuikperf_region_start("submitting", NULL);
        dyn_array_for(i, sections) {
            size_t count = dyn_array_length(sections[i]->pieces);
            for (size_t j = 0; j < count; j += EXPORT_BROADCAST_BATCH) {
                cuikperf_region_start("submit batch", NULL);
                BCache_Job* job = tb_linker_job_new(l, NULL, tb_linker_export_job, NULL, sizeof(ExportJob));
                ExportJob* kid_ctx = (ExportJob*) job->extra;
                kid_ctx->section = sections[i];
                kid_ctx->i       = j;
                kid_ctx->limit   = j + EXPORT_BROADCAST_BATCH <= count ? j + EXPORT_BROADCAST_BATCH : count;

                void* args[2] = { l, job };
                tpool_add_task2(l->jobs.pool, true, bcache_job_forward, 2, args);
                cuikperf_region_end();
            }
        }
        cuikperf_region_end();
        tpool_wait_for_jobs(l->jobs.pool, &l->jobs.done, &l->jobs.count);
        #else
        abort();
        #endif
    } else {
        cuikperf_region_start("submitting", NULL);
        dyn_array_for(i, sections) {
            size_t count = dyn_array_length(sections[i]->pieces);
            for (size_t j = 0; j < count; j += EXPORT_BROADCAST_BATCH) {
                cuikperf_region_start("submit batch", NULL);
                BCache_Job* job = tb_linker_job_new(l, NULL, tb_linker_export_job, NULL, sizeof(ExportJob));
                ExportJob* kid_ctx = (ExportJob*) job->extra;
                kid_ctx->section = sections[i];
                kid_ctx->i       = j;
                kid_ctx->limit   = j + EXPORT_BROADCAST_BATCH <= count ? j + EXPORT_BROADCAST_BATCH : count;

                // Just run jobs immediately, they'll either pause to read more or
                // they'll compllete work, we're single-threaded so there's not much we can do about
                // that.
                if (job->fn(l, job, job->arg)) {
                    tb_linker_job_done(l);
                }
                cuikperf_region_end();
            }
        }
        cuikperf_region_end();

        tpool_wait_for_jobs(l->jobs.pool, &l->jobs.done, &l->jobs.count);
    }
}

// #define XXH_STATIC_LINKING_ONLY
// #define XXH_IMPLEMENTATION
// #include "xxhash.h"
