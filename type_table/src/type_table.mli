(** The other half of the record-count join: the ppx plants site-keyed
    counters before it knows any types (a ppx runs before the type
    checker), and this library recovers the types afterwards from the
    [.cmt] files the compiler writes — each one a serialized typedtree,
    the only artifact that still has both the source position of a
    record literal and the record type the checker resolved it to.
    [bin/main.ml] is the command-line face; the logic lives here so the
    naming and size rules stay testable.

    Types are identified by their {e declaration}, not by the access
    path at the construction: a path is relative to where the checker
    found it (bare ["s"] inside the declaring module, ["M1.s"] outside,
    an alias's name through an alias), so paths both split one type
    across spellings and merge same-named types from sibling modules.
    Every label in the typedtree instead carries its declaration
    location, which is unique per type — so the reader first registers
    every record declaration it sees (with the module path walked down
    to it, and whether all its fields are immutable), then resolves each
    construction to a declaration by its first label's location. Only a
    construction of a type declared outside the scanned tree (Stdlib,
    opam libraries) falls back to the normalized access path. *)

(** ["dune__exe__Demo"] → ["Demo"]; ["runtime__Trace"] →
    ["Runtime.Trace"]; ["sample_structure"] → ["Sample_structure"].
    The compilation unit's display name, from its [.cmt] basename:
    dune's ["__"]-mangling becomes a dotted path (the wrapper module is
    real), except the [dune__exe] executable wrapper, which is dropped
    as pure namespacing noise. *)
val display_unit_name : string -> string

(** Canonical display for an access-path string ([Path.name]) that
    crosses compilation units: ["Dune__exe.A.point"] → ["A.point"]
    (matching what unit [A]'s own rows display), ["Runtime__X.t"] →
    ["Runtime.X.t"]. A path with an unmangled head is returned as is. *)
val normalize_path_name : string -> string

(** Words {e per construction} of a record with [fields] declared
    fields, on the same header-free basis as every other word count in
    this profiler ([Gc.Memprof]'s [allocation.size]): one word per
    field. 0 is meaningful — an [@@unboxed] record, or the inline
    record of an [@@unboxed] single-constructor variant, compiles to
    its bare field and allocates nothing. For mixed blocks with
    sub-word unboxed fields this can overstate by their packing, an
    accepted upper bound. *)
val words_of_representation
  :  fields:int
  -> Types.record_representation
  -> int

module Site : sig
  type t =
    { site : string (** "file:line:col", the ppx's key exactly *)
    ; type_name : string
    ; words : int
    ; immutable : bool
      (** no mutable field in the declaration — the property that lets
          the compiler lift a constant literal of this type to static
          data, and so lets the export drop constant-literal sites *)
    }
end

(** Sites from every readable [.cmt] under the given roots, resolved
    against the declarations found in the same sweep; sorted by site.
    First reader wins on duplicate sites. Unreadable files and
    filesystem potholes (dangling symlinks, vanished entries) cost a
    stderr line each, never the run. *)
val table_of_roots : string list -> Site.t list

val to_json : Site.t list -> Yojson.Safe.t
