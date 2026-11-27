(lang dune 3.25)

(name yuka-traggo)

(using melange 1.0)

(dialect
 (name mlx)
 (implementation
  (extension mlx)
  (merlin_reader mlx)
  (preprocess
   (run mlx-pp %{input-file}))))

(generate_opam_files true)

(source
 (github zakybilfagih/yuka-traggo))

(license GPL-3.0-only)

(authors "Zaky Bilfagih")

(maintainers "Zaky Bilfagih")

; yuka and yuka-server are pinned by `make init`, which patches their opam
; files; Dave's dune and Melange and ache are in yuka-traggo.opam.template.

(package
 (name yuka-traggo)
 (allow_empty)
 (synopsis "Traggo on Yuka: tag-based time tracking")
 (depends
  (ocaml (>= 5.5))
  (dune (>= 3.25))
  melange
  mlx
  yuka
  yuka-server
  ache
  ache-lwt
  lwt
  caqti
  caqti-lwt
  caqti-driver-sqlite3
  yojson
  ptime
  uri
  magic-mime
  mirage-crypto-rng
  safepass
  (alcotest :with-test)))
