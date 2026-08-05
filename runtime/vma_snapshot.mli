(** A snapshot of this process's virtual memory areas (VMAs), read from
    /proc/self/maps. Meant to be taken at a call's start and again at its
    stop; diffing the two tells you which memory regions the OS actually
    handed this process during that window - an independent, OS-level check
    on GC-reported heap growth (see {!Memprof}'s Gc_counters). *)

type region =
  { start_addr : int64
  ; end_addr : int64
  ; perms : string (** e.g. "rw-p" *)
  ; pathname : string (** empty for anonymous mappings *)
  }

type t = region list

(** Parse /proc/self/maps into a list of regions, in file order. *)
val snapshot : unit -> t

(** Regions present in [current] but absent from [baseline], matched by
    address range. Represents memory newly mapped during the window between
    the two snapshots. *)
val new_regions : baseline:t -> current:t -> region list

(** True for anonymous (no pathname), read-write regions - candidates for
    newly-grown OCaml major heap chunks. NOT a proven identification: other
    sources (thread stacks, other libraries' own mmap calls) can also produce
    anonymous RW regions. Meant to be cross-checked against a rise in
    [peak_major_heap_words] over the same window, not trusted alone. *)
val looks_heap_like : region -> bool
