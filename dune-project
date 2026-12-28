(lang dune 3.18)

(name ixprobe)

(version 0.3.0)

(generate_opam_files true)

(source
 (github s-kostyaev/ixprobe))

(authors "Sergey Kostyaev")

(maintainers "Sergey Kostyaev <sskostyaev@gmail.com>")

(license MIT)

(package
 (name ixprobe)
 (synopsis "CDP-backed browser inspection and UI verification CLI for AI agents")
 (description
  "ixprobe connects directly to system Chrome, Chromium, or Brave over the Chrome DevTools Protocol to give AI agents structure-first accessibility snapshots, computed CSS inspection, deterministic layout/console/network checks, annotated screenshots, and interactive user login handoff without Node, Python, Playwright, or bloated MCP tool schemas.")
 (depends
  (ocaml (>= 5.2))
  (dune (>= 3.18))
  core
  core_unix
  async
  async_unix
  yojson
  ppx_jane
  (ppx_expect :with-test)))
