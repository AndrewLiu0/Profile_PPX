// js_of_ocaml runtime stubs for OxCaml primitives the stock jsoo runtime
// does not provide. Without these the bundle raises Failure during module
// initialization - before main.ml can fetch babel_trace.json or render
// anything - which shows up as a blank page and, tellingly, no request for
// the trace in the server log.

// OxCaml's sys.ml declares these as compiler intrinsics:
//   external amd64 : unit -> bool @@ portable = "%arch_amd64"
//   external arm64 : unit -> bool @@ portable = "%arch_arm64"
// The native backend expands a %-primitive inline, but jsoo does not know
// these OxCaml-specific ones and falls back to calling the C-stub name,
// which nothing defines.
//
// Reporting the truth - that a JavaScript target is neither - is not an
// option: sys.ml computes [Sys.arch] at module init from exactly these two
// bools, and its [type arch = Amd64 | Arm64] has no third variant, so
// false/false hits `failwith "Cannot determine architecture"` and crashes
// startup just as surely as the missing primitive did. So one must be
// claimed. amd64 is the honest-enough choice: it names the machine the
// browser is actually running on here. Revisit if this bundle is ever
// served to arm64 clients whose behaviour depends on [Sys.arch] - nothing
// in this viewer reads it today; it is forced by stdlib initialization.

//Provides: caml_sys_const_arch_amd64 const
function caml_sys_const_arch_amd64() {
  return 1;
}

//Provides: caml_sys_const_arch_arm64 const
function caml_sys_const_arch_arm64() {
  return 0;
}

// OxCaml renames OCaml 5's domain-local storage primitives from
// caml_domain_dls_* to caml_domain_tls_*. Delegate to the cell jsoo's own
// runtime already defines, so both names share one store - correct here,
// where JavaScript gives us a single domain.

//Provides: caml_domain_tls_get
//Requires: caml_domain_dls
function caml_domain_tls_get(unit) {
  return caml_domain_dls;
}

//Provides: caml_domain_tls_set
//Requires: caml_domain_dls
function caml_domain_tls_set(a) {
  caml_domain_dls = a;
  return 0;
}
