////////////////////////////////
// Symbol resolving
////////////////////////////////

// HACK(NeGate): remove this later, there shouldn't be PE specific code here
bool defer_read_directives(TB_Linker* l, BCache_Job* job, void* arg);
bool pe_linker_parse_directives(TB_Linker* l, BCache_Job* job, void* arg);

static void tb_linker_resolve_sym(TB_Linker* l, TB_LinkerSymbol* sym);
void tb_linker_resolve_symbol_job(TPool* pool, void** args) {
    TB_Linker* l = args[0];
    TB_LinkerObject* obj = args[1];
    // printf("SEEN %.*s (%d)\n", (int) obj->name.length, obj->name.data, obj->parent != NULL);

    cuikperf_region_start("file scan", NULL);
    tb_linker_worker_init(l);

    // Process directives
    dyn_array_for(i, obj->directives) {
        uint8_t* curr = &obj->file->raw_map[obj->directives[i].offset];
        BCache_Job* job = tb_linker_job_new(l, obj->file, pe_linker_parse_directives, curr, sizeof(TB_LinkerDirective));
        *((TB_LinkerDirective*) job->extra) = obj->directives[i];

        void* args[2] = { l, job };
        tpool_add_task2(l->jobs.pool, true, bcache_job_forward, 2, args);
    }

    dyn_array_for(i, obj->globals) {
        tb_linker_resolve_sym(l, obj->globals[i]);
    }

    cuikperf_region_end();
    tb_linker_job_done(l);
}

static void tb_linker_resolve_sym(TB_Linker* l, TB_LinkerSymbol* sym) {
    sym = tb_linker_root_symbol(l, sym);

    TB_LinkerSectionPiece* p = tb_linker_get_piece(l, sym);
    if (p != NULL && !atomic_exchange(&p->obj->live, true)) {
        // printf("  MARK %.*s\n", (int) sym->name.length, sym->name.data);

        l->jobs.count += 1;
        void* args[3] = { l, p->obj };
        tpool_add_task2(l->jobs.pool, true, tb_linker_resolve_symbol_job, 2, args);
    }
}

void tb_linker_resolve_named(TB_Linker* l, const char* name) {
    TB_LinkerSymbol* sym = tb_linker_find_symbol2(l, name);
    if (sym) {
        tb_linker_resolve_sym(l, sym);
    }
}

void tb_linker_resolve_syms(TB_Linker* l) {
    cuikperf_region_start("resolve", NULL);
    // printf("\n\n\n===\n\n");

    // reset lifetimes
    NBHS_FOR(e, &l->objects) {
        TB_LinkerObject* obj = e.k;
        obj->live = false;
    }

    cuikperf_region_start("root", NULL);
    tb_linker_resolve_named(l, l->entrypoint);

    // Start by resolving all direct object files (and later /wholearchive)
    NBHS_FOR(e, &l->objects) {
        TB_LinkerObject* obj = e.k;
        if (obj->parent != NULL) { continue; }

        // broadcast
        if (!atomic_exchange(&obj->live, true)) {
            l->jobs.count += 1;
            void* args[3] = { l, obj };
            tpool_add_task2(l->jobs.pool, true, tb_linker_resolve_symbol_job, 2, args);
        }
    }
    cuikperf_region_end();

    #if CUIK_ALLOW_THREADS
    cuikperf_region_start("wait for scan", NULL);
    tpool_wait_for_jobs(l->jobs.pool, &l->jobs.done, &l->jobs.count);
    cuikperf_region_end();
    #else
    abort();
    #endif
    cuikperf_region_end();
}

