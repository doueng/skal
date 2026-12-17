;; skal for Guix: guix build -f guix.scm builds bin/skal from this checkout,
;; a snabb checkout and a virke checkout. A static libc-free aarch64 binary
;; for baseline aarch64 (the build runs it to dump its pre-booted core image,
;; and the offload builder is a Neoverse N1, not an Apple M1, so a native or
;; apple_m1 CPU would fault there), with skal's Zig natives (native/sgtg2.zig
;; among them) and every src/skal namespace embedded.
(use-modules (guix packages)
             (guix gexp)
             (guix git-download)
             (guix build-system zig)
             ((guix licenses) #:prefix license:)
             (ice-9 match))

(define %source-dir (dirname (current-filename)))
;; snabb: deps/snabb when the checkout links one, else SNABB_DIR,
;; else a snabb checkout beside this one (../snabb).
(define %snabb-dir
  (canonicalize-path
   (let ((linked (string-append %source-dir "/deps/snabb")))
     (cond ((file-exists? linked) linked)
           ((getenv "SNABB_DIR") => identity)
           (else (string-append (dirname %source-dir) "/snabb"))))))

;; Zig 0.17.1, which Guix does not package yet: snabb's zig.scm, and its
;; build runner compiled once (snabb's zig-cache.scm).
(define zig-0.17 (primitive-load (string-append %snabb-dir "/zig.scm")))
(define zig-cache (primitive-load (string-append %snabb-dir "/zig-cache.scm")))

;; virke: deps/virke when the checkout links one, else VIRKE_DIR, else ../virke.
(define %virke-dir
  (canonicalize-path
   (let ((linked (string-append %source-dir "/deps/virke")))
     (cond ((file-exists? linked) linked)
           ((getenv "VIRKE_DIR") => identity)
           (else (string-append (dirname %source-dir) "/virke"))))))

;; Filter on the path relative to virke, never on a "/.jj" substring: a
;; checkout inside .jj-workspaces/ would lose every file.
(define (virke-file? file _stat)
  (or (string=? file %virke-dir)
      (let ((top (car (string-split (string-drop file (+ 1 (string-length %virke-dir)))
                                    #\/))))
        (not (member top '(".git" ".jj" ".zig-cache" "zig-out"))))))

(define virke-src
  (local-file %virke-dir "virke-checkout" #:recursive? #t #:select? virke-file?))

;; What the build reads from a checkout, and nothing else, so a commit to
;; the docs, tests, specs or spikes rebuilds nothing.
(define (checkout-files dir names)
  (lambda (file stat)
    (or (string=? file dir)
        (let ((rel (string-drop file (+ 1 (string-length dir)))))
          (and (member (car (string-split rel #\/)) names)
               (not (member (basename file) '(".zig-cache" "zig-out"))))))))

(define source-file?
  (checkout-files %source-dir '("build.zig" "build.zig.zon" "native" "src" "LICENSE")))
(define snabb-file?
  (checkout-files %snabb-dir '("build.zig" "build.zig.zon" "runtime" "LICENSE")))

(define-public skal
  (package
    (name "skal")
    (version "0.1.0")
    (source (local-file %source-dir "skal-checkout" #:recursive? #t #:select? source-file?))
    (build-system zig-build-system)
    (arguments
     (list
      #:zig zig-0.17
      #:zig-build-target "aarch64-linux-musl"
      #:zig-release-type "safe"
      #:install-source? #f
      #:zig-build-flags
      #~(list "-Dstrip=true")
      ;; check.sh runs the tests before a commit lands.
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'add-snabb
            (lambda _
              (mkdir-p "deps")
              (copy-recursively #$(local-file %snabb-dir "snabb-checkout" #:recursive? #t
                                              #:select? snabb-file?)
                                "deps/snabb")))
          (add-after 'unpack-dependencies 'add-local-virke
            (lambda _
              (unless (file-exists? "deps/virke")
                (mkdir-p "deps")
                (copy-recursively #$virke-src "deps/virke"
                                  #:log (%make-void-port "w")))
              (unless (file-exists? "deps/snabb/deps/virke")
                (mkdir-p "deps/snabb/deps")
                (symlink "../../virke" "deps/snabb/deps/virke"))))
          (add-after 'configure 'use-zig-musl
            (lambda _ (unsetenv "ZIG_LIBC")))
          (add-after 'configure 'warm-zig-cache
            (lambda _
              (copy-recursively #$zig-cache "/tmp/zig-cache" #:log (%make-void-port "w"))
              (for-each make-file-writable (find-files "/tmp/zig-cache" #:directories? #t))))
          ;; The core image is appended to the binary; strip would cut it off.
          (delete 'strip)
          ;; patch-shebangs follows the install in both zig-build-systems:
          ;; 'install until Guix merged it into 'build+install (3 Nov 2026).
          (add-before 'patch-shebangs 'move-to-bin
            (lambda _
              (mkdir-p (string-append #$output "/bin"))
              (rename-file (string-append #$output "/skal")
                           (string-append #$output "/bin/skal")))))))
    (supported-systems '("aarch64-linux"))
    (home-page "https://github.com/doueng/skal")
    (synopsis "Clojure shell on an embedded snabb, as one static binary")
    (description
     "skal is an interactive shell whose language is Clojure, running on
snabb with Zig natives for parsing, width, /proc and structured tables
(sgtg2).  The binary carries a pre-booted core image, so it starts in about
a millisecond.")
    (license license:expat)))

skal
