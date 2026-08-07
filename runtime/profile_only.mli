(** The [PROFILE_ONLY] re-bench filter. When the environment variable is set,
    {!Babel_bench_runtime.bench} measures only the [let%profile] bindings it
    names; every other binding runs un-instrumented, skipping its whole
    sampling quota. Combined with {!Trace.save}'s merge-on-save, this is the
    fast edit-compare loop: rerun with [PROFILE_ONLY=fib] and only [fib]'s
    shelf is re-measured — its previous measurement becomes the shelf's
    [baseline].

    The variable holds comma-separated patterns; a binding is measured if any
    pattern accepts it:

    - [fib] — a bare name matches that function in any file.
    - [demo.ml:fib] or [demo/demo.ml:fib] — a [file:function] pattern pins
      the function to a file, matched on the full dune-root-relative path or
      any [/]-boundary suffix of it (so [demo.ml:fib] means [.../demo.ml],
      never [my_demo.ml]). Use this when two files profile bindings with the
      same name.

    Whitespace around patterns and around the colon is ignored; empty
    patterns, and [file:] patterns naming no function, are dropped. *)
type t

(** ["PROFILE_ONLY"] *)
val env_var : string

val of_string : string -> t

(** [None] when the variable is unset or holds no usable pattern — an empty
    filter means "measure everything", not "measure nothing". *)
val from_env : unit -> t option

(** The text of the first pattern accepting the binding, or [None] when the
    filter rejects it. Returning the pattern (rather than a bool) lets
    {!Babel_bench_runtime.bench} track which patterns ever fired, so a typo'd
    pattern warns at exit even beside a working one. *)
val first_match : t -> file:string -> function_name:string -> string option

val matches : t -> file:string -> function_name:string -> bool

(** Every pattern's text, in the order given. *)
val pattern_texts : t -> string list

(** The raw value the filter was parsed from, for error messages. *)
val to_string : t -> string
