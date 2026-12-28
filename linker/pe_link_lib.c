
enum {
    LAZY_IMPORT_BATCH_SIZE   = 1024,
    LAZY_IMPORT_STRTAB_MUNCH = 64*1024,
};

static size_t ideally_fast_skip16(const char* strtab, int limit, size_t str_head, size_t str_tail) {
    #if USE_INTRIN && CUIK__IS_X64
    size_t j = 0;
    while (j < limit && str_head + 16 <= str_tail) {
        // Skip 16B each time we don't reach the limit
        __m128i str128  = _mm_loadu_si128((__m128i*) &strtab[str_head]);
        __m128i zero128 = _mm_set1_epi8('\0');
        uint32_t null_mask = _mm_movemask_epi8(_mm_cmpeq_epi8(str128, zero128));
        int nulls = __builtin_popcount(null_mask);
        if (j + nulls >= limit) {
            break;
        }
        str_head += 16, j += nulls;
    }
    #else
    size_t j = i;
    #endif

    // Skip strings
    while (j < limit && str_head < str_tail) {
        j += strtab[str_head] == 0;
        str_head += 1;
    }

    assert(str_head == str_tail || j == limit);
    return str_head;
}

// static void process_lib_file(TB_Linker* l, BCache_Job* job, TB_LinkerObject* obj);
static bool step_lib_file(TB_Linker* l, BCache_Job* job, TB_LinkerObject* obj, TB_Slice prefetch) {
    BCache_File* file = obj->file;
    uint8_t* raw_map = file->raw_map;

    assert(obj->offset == 0 && "No nested libs... yet?");
    TB_LinkerArchive* lib = (TB_LinkerArchive*) obj;

    while (lib->reader.head < lib->reader.limit) {
        if (!bcache_array_reader_consume(l, &lib->reader, job, 16*1024, false)) {
            return false;
        }

        // Wait until we can grab the entire member header
        size_t member_header_top = lib->member_pos + sizeof(COFF_ArchiveMemberHeader);
        if (member_header_top > lib->reader.head) {
            continue;
        }

        COFF_ArchiveMemberHeader* header = (COFF_ArchiveMemberHeader*) &raw_map[lib->member_pos];
        bool is_first_or_second = header->name[0] == '/' && header->name[1] == ' ';
        bool is_longnames       = header->name[0] == '/' && header->name[1] == '/' && header->name[2] == ' ';
        size_t content_length = tb__parse_decimal_int(sizeof(header->size), header->size);

        size_t next_member_pos = lib->member_pos + sizeof(COFF_ArchiveMemberHeader) + content_length;
        next_member_pos = (next_member_pos + 1) & ~1;

        if (is_longnames) {
            lib->longnames_base = lib->member_pos + sizeof(COFF_ArchiveMemberHeader);
            lib->longnames_size = content_length;
            lib->member_pos = next_member_pos;
            continue;
        } else if (memcmp(header->name, "/<XFGHASHMAP>/  ", 16) == 0) {
            // Skip XFGHASHMAP, has something to do with Win11 control flow guards? idk, idc
        } else if (!is_first_or_second) {
            // Load object file
            TB_Slice name = (TB_Slice){ (uint8_t*) header->name, strchr(header->name, ' ') - header->name };
            if (name.data[0] == '/' && (name.data[1] >= '0' && name.data[1] <= '9')) {
                size_t num = tb__parse_decimal_int(sizeof(header->name) - 1, (char*) header->name + 1);
                uint8_t* str = &file->raw_map[lib->longnames_base + num];

                size_t str_limit = num;
                while (str_limit < lib->longnames_size && file->raw_map[lib->longnames_base + str_limit] != 0) {
                    str_limit++;
                }
                assert(str_limit != num);
                name = (TB_Slice){ str, str_limit - num };
            }
            // printf("LOAD %.*s @ %zu (%.3f MiB)\n", (int) name.length, name.data, (uint8_t*) header - file->raw_map, content_length / (1024.0 * 1024.0));

            // create object file, we don't know the name
            // of it just yet but that'll be filled in soon.
            cuikperf_region_start("insert", NULL);
            TB_LinkerObject* obj = tb_linker_moar_mem(sizeof(TB_LinkerObject));
            *obj = (TB_LinkerObject){
                .linker = l,
                .time   = lib->member_pos,
                .name   = name,
                .parent = &lib->header,
                .file   = lib->header.file,
                .offset = lib->member_pos + sizeof(COFF_ArchiveMemberHeader),
                .size   = content_length,
            };
            cuikperf_region_end();

            TB_LinkerObject* k = objhs_intern(&l->objects, obj);
            if (k == obj) {
                tb_linker_issue_prefetch(obj->linker, obj);
            } else {
                tb_linker_free_mem(k, sizeof(TB_LinkerObject));
            }
        }

        // We're only looking to skim the headers
        bcache_array_reader_seek(l, &lib->reader, job, next_member_pos);
        lib->member_pos = next_member_pos;
    }
    return true;
}

// uint64_t start = __rdtsc();
// lib->hashes += symhs_hash(s);
// lib->total_time += __rdtsc() - start;
