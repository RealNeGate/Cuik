#pragma once
#include <common.h>
#include <futex.h>
#include <pool.h>
#include <file_map.h>
#include <dyn_array.h>
#include <tb_linker.h>

#if CUIK_ALLOW_THREADS
#include <threads.h>
#endif

#ifdef CONFIG_HAS_TB
#include <tb.h>
#endif

#include <nbhm.h>

#if 0 // CONFIG_HAS_TB
#include "../tb/tb_internal.h"
#endif

#if 0 // CONFIG_HAS_TB
#define cuikperf_region_start(...) (0)
#define cuikperf_region_end() (0)

#undef CUIK_TIMED_BLOCK
#undef CUIK_TIMED_BLOCK_ARGS
#define CUIK_TIMED_BLOCK(label) for (uint64_t __i = (0); __i < 1; __i++)
#define CUIK_TIMED_BLOCK_ARGS(label, extra) for (uint64_t __i = (0); __i < 1; __i++)
#endif

enum {
    // should at least be 60 (archive member header) + 20 (COFF header), rounded
    // to the next pow2.
    PREFETCH_BLOCK_SIZE = 4096 - 60,
    FILE_BLOCK_SIZE     = 64*1024,

    LINKER_MAX_READAHEAD = 256 * 1024,

    BCACHE_STREAM_JOBS = 4,
};

typedef void TB_LinkerAppendFn(TPool* pool, void** args);
typedef struct TB_LinkerSymbol TB_LinkerSymbol;

typedef struct TB_LinkerObject TB_LinkerObject;
typedef struct TB_LinkerArchive TB_LinkerArchive;

typedef struct BCache_Job BCache_Job;
typedef bool BCache_Fn(TB_Linker* l, BCache_Job* job, void* arg);

enum {
    BCACHE_MAX_SNOOPERS = 4096,
    BCACHE_MAX_PROBES   = 32,
};

typedef struct {
    _Atomic(uint64_t) reserve;
    _Atomic(uint64_t) commit;
} BCache_Row;

typedef struct {
    int fd;
    size_t size;
    size_t row_count;
    size_t true_limit;
    size_t block_count;
    // Virtual address range for the file, we're managing our own
    // cache.
    uint8_t* raw_map;
    // Track which blocks are ready in this request
    BCache_Row rows[];
} BCache_File;

// This is a coroutine that's capable of BCache read requests.
struct BCache_Job {
    int id;
    BCache_File* file;

    bool no_more_reads;
    uint64_t read_start;

    // Wait state
    struct BCache_Wait {
        // Read range
        uint32_t base, limit;
        // Next block to read
        _Atomic uint32_t tail;
        // Whichever sequential range we've
        // guarantee'd to read, since the block
        // reads can come in out of order.
        _Atomic uint32_t head;
        // When to wake up the job to actually do work
        _Atomic uint32_t watchpoint;

        // How many requests we have in the pipe
        _Atomic uint32_t pipe_avail;

        // If we're running the job and get a notification, we'll just queue it up
        _Atomic int notifs;
    } wait;

    // Run state
    int state;
    BCache_Fn* fn;
    void* arg;

    char extra[];
};

typedef struct {
    uint32_t block;
    BCache_Job* job;
} BCache_Entry;

// block cache, we're not depending on the OS for file caching so
// we need an approach to avoiding duplicate block reads.
typedef struct {
    _Atomic(BCache_Entry) entries[BCACHE_MAX_SNOOPERS];
} BCache;

typedef struct {
    size_t offset, size;
} TB_LinkerDirective;

// basically an object file or a library
struct TB_LinkerObject {
    TB_Slice name;
    TB_Linker* linker;
    uint64_t time;

    TB_LinkerObject* parent;

    // returns true, when the job has completed
    bool (*step)(TB_Linker* l, BCache_Job* job, TB_LinkerObject* obj, TB_Slice prefetch);

    struct {
        BCache_File* file;
        size_t offset;
        size_t size;

        int stage;
        size_t skip_header;

        // BigCOFF
        bool is_big;
        uint8_t* sections;

        size_t symbol_count;
        size_t section_count;
        size_t symbol_table_pos;
        uint8_t* symbol_table;

        DynArray(TB_LinkerSymbol*) globals;
        DynArray(TB_LinkerDirective) directives;
    };

    #ifdef CONFIG_HAS_TB
    // if not-NULL, the sections for the are in a TB_Module.
    TB_Module* module;
    #endif

    // Some section piece was marked that is contained by this object
    _Atomic bool live;
};

struct TB_LinkerArchive {
    TB_LinkerObject header;

    size_t member_pos;
    size_t prefetch_pos;
    int firstsecond_cnt;

    // Lazy symbol parsing
    int stage;
    size_t member_count;
    uint32_t* members;
    size_t symbol_count;
    uint16_t* symbols;

    size_t strtab_pos;
    size_t symbol_i;

    size_t second_base;
    size_t second_size;

    size_t longnames_base;
    size_t longnames_size;

    DynArray(TB_LinkerObject*) objects;

    uint64_t hashes;
    uint64_t total_time;
};

typedef enum {
    TB_LINKER_PIECE_CODE      = 1,
    TB_LINKER_PIECE_COMDAT    = 2,

    // by the time GC is done, this is resolved and we can
    // assume any pieces without this set are dead.
    TB_LINKER_PIECE_LIVE      = 4,
} TB_LinkerPieceFlags;

typedef struct TB_LinkerReloc {
    uint32_t src_offset;
    uint16_t type;
    int16_t addend;
    TB_LinkerSymbol* target;
} TB_LinkerReloc;

typedef enum {
    // doesn't get written to the image, just describes virtual memory
    PIECE_BSS,
    // Write from memory
    PIECE_BUFFER,
    // Range within a file
    PIECE_FILE,
    // Write TB_ModuleSection
    PIECE_MODULE_SECTION,
    // Write the TB module's pdata section
    PIECE_PDATA,
} TB_LinkerSectionPieceKind;

// it's a linked list so i can do dumb insertion while parsing the pieces, once
// we're doing layouting a sorted array will be constructed.
struct TB_LinkerSectionPiece {
    _Atomic(TB_LinkerSectionPiece*) next;

    TB_LinkerSection* parent;
    TB_LinkerObject* obj;

    _Atomic(uint8_t) flags;
    uint8_t kind, align_log2;

    // offset wrt the final file.
    uint32_t offset, size;
    // for consistent layout (since we're doing so much parallel stuff)
    uint32_t order;
    // points to where the object-file specific relocation data lies
    uint32_t reloc_pos, reloc_count;

    // mostly for COMDAT associative sections
    DynArray(TB_LinkerSectionPiece*) assoc;

    // mostly compact table from per-file symbol index -> symbol (some
    // indices are NULL because they map to COFF aux data)
    TB_LinkerSymbol** symbol_map;

    union {
        // kind=PIECE_FILE
        struct {
            BCache_File* file;
            uint32_t file_size;
            uint32_t file_offset;
        };

        // kind=PIECE_BUFFER
        struct {
            const uint8_t* buf;
            uint32_t buf_size;
        };

        // kind=PIECE_MODULE_SECTION
        TB_ModuleSection* ir_section;
    };
};

typedef enum {
    TB_LINKER_SECTION_DISCARD = 1,
} TB_LinkerSectionFlags;

typedef struct {
    TB_Slice name;

    uint32_t number;
    uint32_t name_pos;
    uint32_t flags;

    // virtual layout (vsize is just size with virtual alignment)
    uint64_t address;

    size_t offset;
    size_t size;

    DynArray(TB_LinkerSection*) sections;
} TB_LinkerSegment;

struct TB_LinkerSection {
    TB_Slice name;
    TB_LinkerSegment* segment;

    TB_LinkerSectionFlags generic_flags;
    uint32_t flags;

    // in-segment layout (size is just the sum of all final raw datas aligned)
    size_t offset;
    size_t size;

    _Atomic size_t piece_count;
    _Atomic(TB_LinkerSectionPiece*) list;

    _Atomic int sort_job_counter;

    // once we finish layouting, it's kinda nice to just
    // operate on the array stuff (mostly just fed to the
    // exporter shit)
    DynArray(TB_LinkerSectionPiece*) pieces;
};

static uint64_t tb_linker_section_rva(TB_LinkerSection* s) { return s->segment->address + s->offset; }
static uint64_t tb_linker_section_file_pos(TB_LinkerSection* s) { return s->segment->offset + s->offset; }

typedef enum TB_LinkerSymbolTag {
    TB_LINKER_SYMBOL_UNKNOWN = 0,

    // archive symbol
    TB_LINKER_SYMBOL_LAZY,

    // external linkage
    TB_LINKER_SYMBOL_COMDAT,
    TB_LINKER_SYMBOL_NORMAL,

    // used for windows stuff as "__ImageBase"
    TB_LINKER_SYMBOL_IMAGEBASE,

    // TB defined
    TB_LINKER_SYMBOL_TB,

    // import thunks
    TB_LINKER_SYMBOL_THUNK,

    // imported from shared object (named with __imp_)
    TB_LINKER_SYMBOL_IMPORT,

    TB_LINKER_SYMBOL_ABSOLUTE,
} TB_LinkerSymbolTag;

typedef enum TB_LinkerSymbolFlags {
    TB_LINKER_SYMBOL_WEAK    = 1,
    TB_LINKER_SYMBOL_USED    = 2,
    TB_LINKER_SYMBOL_GLOBAL  = 4,
    TB_LINKER_SYMBOL_ARCHIVE = 8,
} TB_LinkerSymbolFlags;

typedef enum {
    TB_LINKER_COMDAT_NONE,

    TB_LINKER_COMDAT_NODUP,

    // pick whichever (for threading reasons we'll use
    // the piece's order info for consistency).
    TB_LINKER_COMDAT_ANY,
} TB_LinkerComdatRule;

typedef struct {
    TB_Slice libpath;

    mtx_t lock;
    DynArray(TB_LinkerSymbol*) thunks;

    void* header;
    uint64_t *iat, *ilt;
} ImportTable;

// all symbols appended to the linker are converted into
// these and used for all kinds of relocation resolution.
struct TB_LinkerSymbol {
    TB_Slice name;
    TB_LinkerSymbolTag tag;

    struct {
        _Atomic(TB_LinkerSymbolFlags) flags;

        // cache during the mark and export phase to
        // avoid looking up existing entries again.
        _Atomic(TB_LinkerSymbol*) root;
    };

    union {
        // for unknown syms (and lazy symbols)
        struct {
            _Atomic(TB_LinkerSymbol*) weak_alt;
        };

        // for normal symbols
        struct {
            TB_LinkerSectionPiece* piece;
            uint32_t secrel;
        } normal;

        uint32_t absolute;
        uint32_t imagebase;

        struct {
            _Atomic(TB_LinkerSymbol*) weak_alt;
            TB_LinkerArchive* lib;
            uint32_t offset;
        } lazy;

        // for IR module symbols
        struct {
            TB_LinkerSectionPiece* piece;
            TB_Symbol* sym;
        } tb;

        // for PE imports
        struct {
            ImportTable* table;
            // this is the location the thunk will call
            uint32_t ds_address;
            // this is the ID of the thunk
            uint32_t thunk_id;
            // TODO(NeGate): i don't remember rn
            uint16_t ordinal;
        } import;

        TB_LinkerSymbol* thunk;
    };
};

typedef struct {
    TB_Slice from, to;
} TB_LinkerCmd;

// Format-specific vtable:
typedef struct TB_LinkerVtbl {
    void (*init)(TB_Linker* l);
    int  (*find_lib)(TB_Linker* l, const char* file_name, char* out_path, size_t* out_size);

    // if the input file is missing a name or size, we handle that here alongside
    // parsing the header to know what we're even looking at.
    bool (*classify_input)(TB_Linker* l, BCache_Job* job, TB_LinkerObject* obj);

    TB_LinkerSymbol* (*find_reloc_target)(TB_Linker* l, TB_LinkerSectionPiece* p, void* reloc_ptr, size_t i);
    void (*parse_reloc)(TB_Linker* l, TB_LinkerSectionPiece* p, void* reloc_ptr, size_t reloc_i, TB_LinkerReloc* out_reloc);
    bool (*export)(TB_Linker* l, const char* file_name);
} TB_LinkerVtbl;

typedef void (*RelocParser)(TB_Linker* l, TB_LinkerSectionPiece* p, void* reloc_ptr, size_t reloc_i, TB_LinkerReloc* out_reloc);
typedef TB_LinkerSymbol* (*RelocTarget)(TB_Linker* l, TB_LinkerSectionPiece* p, void* reloc_ptr, size_t reloc_i);

typedef struct TB_Linker TB_Linker;
struct TB_Linker {
    TB_Arch target_arch;

    const char* entrypoint;
    TB_WindowsSubsystem subsystem;

    // used for consistent layouting
    _Atomic uint64_t time;

    TB_LinkerVtbl vtbl;

    // namehs
    NBHM symbols;  // TB_LinkerSymbol*
    NBHS sections; // TB_LinkerSection*
    NBHS imports;  // ImportTable*
    // tracking the linker objects
    NBHS objects;  // TB_LinkerObject*

    // sometimes people ask to import
    // the same libs a bunch of times.
    NBHS libs;    // strhs

    NBHS unresolved_symbols;

    // Post layout info:
    DynArray(TB_LinkerSection*) sections_arr;
    DynArray(TB_LinkerSegment*) segments;
    DynArray(ImportTable*) sorted_imports;

    // During symbol inflation, it'll represent which TB_LinkerObject* are waiting to be parsed.
    // During Mark-Live, we track which TB_LinkerSectionPiece* have not been resolved yet.
    DynArray(void*) worklist;
    _Atomic bool defer_jobs;

    uint32_t trampoline_rva;
    size_t trampoline_pos;  // relative to the .text section
    TB_Emitter trampolines; // these are for calling imported functions

    // Exporter info:
    size_t output_cap;
    uint8_t* output;

    // Windows specific:
    //   on windows, we use DLLs to interact with the OS so
    //   there needs to be a way to load these immediately,
    //   imports do just that.
    //
    // this is where all the .reloc stuff from object files goes
    TB_LinkerSectionPiece* main_reloc;
    uint32_t iat_pos;
    // used for a few boring resources like the defaultlib list
    mtx_t lock;
    DynArray(const char*) default_libs;
    DynArray(const char*) libpaths;
    DynArray(TB_LinkerCmd) alternate_names;
    DynArray(TB_LinkerCmd) merges;

    BCache bcache;

    struct {
        TPool* pool;

        _Alignas(64) Futex done;
        _Alignas(64) Futex count;
    } jobs;

    _Alignas(64) bool is_exporting;
};

extern thread_local int linker_thread_id;
extern thread_local bool linker_thread_init;
extern thread_local TB_Arena linker_tmp_arena;
extern thread_local TB_Arena linker_perm_arena;

static size_t smin(size_t a, size_t b) { return a < b ? a : b; }
static size_t smax(size_t a, size_t b) { return a > b ? a : b; }

void tb_linker_unresolved_sym(TB_Linker* l, TB_Slice name);

TB_LinkerSectionPiece* tb_linker_get_piece(TB_Linker* l, TB_LinkerSymbol* restrict sym);
void tb_linker_associate(TB_Linker* l, TB_LinkerSectionPiece* a, TB_LinkerSectionPiece* b);

// TB helpers
size_t tb__get_symbol_pos(TB_Symbol* s);

TB_LinkerSymbol* tb_linker_import_symbol(TB_Linker* l, TB_Slice name);
void tb_linker_lazy_resolve(TB_Linker* l, TB_LinkerSymbol* sym);

size_t tb_linker_apply_reloc(TB_Linker* l, TB_LinkerSectionPiece* p, uint8_t* out, uint32_t section_rva, uint32_t trampoline_rva, size_t reloc_i, size_t head, size_t tail);
void tb_linker_symbol_weak(TB_Linker* l, TB_LinkerSymbol* sym, TB_LinkerSymbol* alt);

TB_LinkerSymbol* tb_linker_symbol_insert(TB_Linker* l, TB_LinkerSymbol* sym, bool owned);
TB_LinkerSymbol* tb_linker_new_symbol(TB_Linker* l, size_t len, const char* name);
TB_LinkerSymbol* tb_linker_find_symbol(TB_Linker* l, TB_Slice name);
TB_LinkerSymbol* tb_linker_find_symbol2(TB_Linker* l, const char* name);

TB_LinkerSymbol* tb_linker_root_symbol(TB_Linker* l, TB_LinkerSymbol* sym);
TB_LinkerSegment* tb_linker_find_segment(TB_Linker* linker, const char* name);

// Sections
TB_LinkerSection* tb_linker_find_section(TB_Linker* linker, const char* name);
TB_LinkerSection* tb_linker_find_or_create_section(TB_Linker* linker, size_t len, const char* name, uint32_t flags);

TB_LinkerSectionPiece* tb_linker_append_piece(TB_LinkerSection* section, int kind, size_t size, TB_LinkerObject* obj);

void tb_linker_merge_sections(TB_Linker* linker, TB_LinkerSection* from, TB_LinkerSection* to);
void tb_linker_append_module_section(TB_Linker* l, TB_LinkerObject* mod, TB_ModuleSection* section, uint32_t flags);
void tb_linker_append_module_symbols(TB_Linker* l, TB_Module* m);

uint64_t tb__get_symbol_rva(TB_LinkerSymbol* sym);

size_t tb__pad_file(uint8_t* output, size_t write_pos, char pad, size_t align);
void tb_linker_apply_module_relocs(TB_Linker* l, TB_Module* m, TB_LinkerSection* text, uint8_t* output);
size_t tb__apply_section_contents(TB_Linker* l, uint8_t* output, size_t write_pos, TB_LinkerSection* text, TB_LinkerSection* data, TB_LinkerSection* rdata, size_t section_alignment, size_t image_base);
bool tb__linker_is_library_new(TB_Linker* l, const char* file_name);
void tb__linker_module_parse_reloc(TB_Linker* l, TB_LinkerSectionPiece* p, void* reloc_ptr, size_t reloc_i, TB_LinkerReloc* out_reloc);

void tb_linker_push_named(TB_Linker* l, const char* name);
void tb_linker_mark_live(TB_Linker* l);

void tb_linker_job_tail(TB_Linker* l, tpool_task_proc* fn, int count, void** args);
void tb_linker_job_submit_1(TB_Linker* l, tpool_task_proc* fn, void* arg);
void tb_linker_job_submit_N(TB_Linker* l, tpool_task_proc* fn, int count, void** args);
void tb_linker_job_done(TB_Linker* l);

void bcache_job_forward(TPool* pool, void** args);

// General linker job
void tb_linker_export_pieces(TB_Linker* l);

// do layouting (requires GC step to complete)
bool tb_linker_layout(TB_Linker* l);
void tb_linker_print_map(TB_Linker* l);
void tb_linker_complete_appends(TB_Linker* l);

BCache_Job* tb_linker_job_new(TB_Linker* l, BCache_File* file, BCache_Fn* fn, void* arg, size_t extra);

void tb_linker_job_file(BCache_Job* job, BCache_File* file);
void tb_linker_job_read(TB_Linker* l, BCache_Job* job, size_t offset, size_t size, void** buffer);
bool tb_linker_job_read_FAST(TB_Linker* l, BCache_Job* job, size_t offset, size_t size, void** buffer);
void tb_linker_job_prefetch(TB_Linker* l, BCache_File* file, size_t offset, size_t size);

void tb_linker_issue_prefetch(TB_Linker* l, TB_LinkerObject* obj);
bool tb_linker_input_fn(TB_Linker* l, BCache_Job* job, void* arg);

void  tb_linker_worker_init(TB_Linker* l);
void* tb_linker_moar_mem(size_t size);
void  tb_linker_free_mem(void* ptr, size_t size);

bool tb_linker_job_is_cached(TB_Linker* l, BCache_File* file, size_t offset, size_t size);

void bcache_start_stream(TB_Linker* l, BCache_Job* job, BCache_File* file, size_t base, size_t limit, size_t watchpoint);

char* tb_linker_local_push(void);
void  tb_linker_local_pop(char* savepoint);
void* tb_linker_alloc_local(size_t size);

TB_Slice tb_linker_get_base_name(TB_Slice name);

void dispatch_obj_job(TPool* pool, void** args);

