(** Process-level memory/fault counters read directly from the OS via
    /proc/self/status and /proc/self/stat independent of the GC*)

type t = {
  rss : int;
      (** VmRSS - physical RAM currently resident for this process, in KiB *)
  peak_rss : int;
      (** VmHWM - the highest RSS this process has ever reached, in KiB.
          For the whole process's physical footprint *)
  swap : int;
      (** VmSwap - how much of this process is currently paged out to
          disk *)
  rss_anon : int;
      (** RssAnon - anonymous memory *)
  rss_file : int;
      (** RssFile - backed by files *)
  rss_shmem : int;
      (** RssShmem - shared memory. *)
  minor_faults : int;
  major_faults : int;
  voluntary_ctxt_switches : int;
  nonvoluntary_ctxt_switches : int;
  pte : int;
      (** VmPTE - memory consumed by this process's own page tables *)
}

val zero : unit -> t
(** All-zero value. *)

val snapshot : unit -> t
(** Read and parse /proc/self/status and /proc/self/stat right now. *)

val diff : t -> t -> t
(** [diff current baseline] - what changed between [baseline] and
    [current], field by field. *)
