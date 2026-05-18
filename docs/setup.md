# Setup — SBCL + Lem for the Bitcoin-Lisp project

This guide gets you from a fresh machine to a working development environment
for the Lisp Bitcoin reimplementation: a Common Lisp compiler, a package
manager, an editor with REPL integration, and the two C libraries the
consensus code expects to FFI against.

If you already have a Common Lisp workflow you're happy with (Emacs+SLIME,
Vim+Vlime, VS Code+Alive, etc.), skip to [Project setup](#project-setup);
none of the per-doc pseudocode is editor-specific.

## What you'll install

| Component | Why |
|-----------|-----|
| **SBCL** | The Common Lisp compiler. Fast, mature, the de-facto choice for serious CL work. |
| **Quicklisp** | The standard CL library manager. Resolves `(ql:quickload :foo)` against a curated dist. |
| **Lem** | A Common-Lisp-native editor with built-in REPL, paredit, debugger, and SLIME-style integration. Primary editor recommendation for this project. |
| **libsecp256k1** | C library used via CFFI for ECDSA + Schnorr + ellswift. See doc 02. |
| **LevelDB** | C library used via CFFI for the chainstate and block-index DBs. See docs 06, 07. |

Pick your OS section below, then follow the universal sections (Quicklisp,
Project setup, Verification) at the end.

---

## macOS (Homebrew)

```sh
# Compiler + libraries
brew install sbcl secp256k1 leveldb

# Lem editor
brew install lem

# (Optional) Roswell — a CL version manager + script launcher. Skip if you
# don't need multiple SBCL versions or to share scripts across machines.
brew install roswell
```

Verify the installs land in `PATH`:

```sh
sbcl --version            # should print "SBCL 2.x.y"
lem --version             # should print the Lem version
pkg-config --modversion libsecp256k1
pkg-config --modversion leveldb
```

If `pkg-config` reports "not found," Homebrew's pkgconfig files may not
be on `PKG_CONFIG_PATH`. Add this to `~/.zshrc`:

```sh
export PKG_CONFIG_PATH="$(brew --prefix)/lib/pkgconfig:$PKG_CONFIG_PATH"
```

## Linux (Debian / Ubuntu)

```sh
sudo apt update
sudo apt install -y \
  sbcl \
  libsecp256k1-dev \
  libleveldb-dev \
  build-essential pkg-config curl git
```

Lem isn't yet packaged for Debian/Ubuntu. Install via Roswell (recommended)
or build from source.

Roswell route:

```sh
sudo apt install -y autoconf automake libcurl4-openssl-dev
curl -L https://raw.githubusercontent.com/roswell/roswell/release/scripts/install-for-ci.sh | sh
ros install fukamachi/sbcl-bin   # SBCL via Roswell, optional if apt's sbcl works
ros install lem-project/lem
echo 'export PATH="$HOME/.roswell/bin:$PATH"' >> ~/.bashrc
exec $SHELL
```

Source build (if Roswell isn't an option):

```sh
git clone https://github.com/lem-project/lem.git
cd lem
make sbcl-ncurses        # terminal version; "make sbcl-sdl2" for GUI
sudo make install
```

## Linux (Arch / Manjaro)

```sh
sudo pacman -S sbcl libsecp256k1 leveldb pkgconf
# Lem from AUR:
yay -S lem
```

## Windows

The smoothest path is **WSL2 with Ubuntu**, then follow the Debian/Ubuntu
section above. Native Windows builds of SBCL + Lem exist but FFI to
libsecp256k1/LevelDB is more friction than it's worth at this stage.

If you do go native: install SBCL from <http://www.sbcl.org/platform-table.html>,
build libsecp256k1 + LevelDB via vcpkg, install Lem via Roswell.

---

## Quicklisp installation

Quicklisp is needed for `cffi`, `bordeaux-threads`, and most other CL
dependencies. One-time setup:

```sh
curl -O https://beta.quicklisp.org/quicklisp.lisp
sbcl --load quicklisp.lisp \
     --eval '(quicklisp-quickstart:install)' \
     --eval '(ql:add-to-init-file)' \
     --eval '(sb-ext:exit)'
rm quicklisp.lisp
```

The `add-to-init-file` step writes a few lines to `~/.sbclrc` so every
subsequent `sbcl` invocation has Quicklisp loaded. Verify:

```sh
sbcl --eval '(ql:quickload :cffi)' --eval '(sb-ext:exit)'
```

You should see Quicklisp resolve `cffi` and its dependencies, then exit
without error.

---

## Lem configuration

Lem reads `~/.lem/init.lisp` on startup. A minimal config that's good
for working on this project:

```lisp
;; ~/.lem/init.lisp

;; Use SBCL as the REPL implementation (default; explicit for clarity).
(setf lem-lisp-mode:*default-lisp-implementation* :sbcl)

;; Show line numbers.
(lem-vi-mode:*line-number-mode* t)
(setf lem-core:*line-number* t)

;; Pick a theme — built-in themes include emacs-dark, base16-tomorrow-night,
;; spacemacs-dark, etc. List them with M-x list-color-themes inside Lem.
(lem-core:load-theme "spacemacs-dark")

;; Treat tabs as 2-space indents in Lisp files (Lem's CL default is fine,
;; this is a nudge for any non-Lisp files you open).
(setf (variable-value 'tab-width :global) 2)
(setf (variable-value 'indent-tabs-mode :global) nil)

;; Auto-load the Bitcoin-Lisp project's ASDF system on startup, so
;; M-x slime-repl gives you a REPL in :bitcoin-lisp/consensus.
(asdf:initialize-source-registry
 '(:source-registry
   (:tree "/Users/rob/projects/bitcoin-lisp/")
   :inherit-configuration))
```

Adjust the `:tree` path to wherever you'll clone the implementation
repo. The `bitcoin-lisp-docs` repo (where this file lives) doesn't
contain Lisp source yet — it's the documentation that will inform the
sibling implementation repo.

### Lem key bindings worth knowing

| Keys | Action |
|------|--------|
| `M-x` | Run a Lem command (like Emacs). |
| `C-c C-k` | Compile-and-load the current file into the REPL. |
| `C-c C-c` | Compile the form at point. |
| `C-x C-e` | Evaluate the form before point; show result in echo area. |
| `C-c M-p` | Switch to the REPL package matching the current buffer. |
| `M-.` | Jump to definition (works across loaded systems). |
| `M-,` | Jump back. |
| `C-c C-d d` | Describe symbol at point. |
| `C-c C-d h` | Show docstring + ASCII argument hints. |
| `C-h k <keys>` | Describe what a key chord does. |
| `M-x slime-repl` | Open a REPL buffer. |

Lem ships with paredit-style structural editing on by default in
`lisp-mode`; `M-(`, `C-M-f`, `C-M-b`, `C-)`, `C-(` etc. behave as in
paredit.

---

## Project setup

The documentation lives at `bitcoin-lisp-docs/`; the implementation lives
in a sibling repo `bitcoin-lisp/`. Initialize the sibling:

```sh
mkdir -p ~/projects/bitcoin-lisp
cd ~/projects/bitcoin-lisp
git init -q -b main

# Minimal ASDF system for the consensus package (see doc 16).
mkdir -p src/consensus test/consensus
cat > bitcoin-lisp.asd <<'EOF'
(defsystem "bitcoin-lisp/consensus"
  :description "Bitcoin consensus rules — pure Common Lisp."
  :version "0.0.1"
  :license "MIT"
  :depends-on (#:cffi #:bordeaux-threads)
  :pathname "src/consensus/"
  :components ((:file "package")
               ;; (:file "primitives" :depends-on ("package"))
               ;; (:file "serialization" :depends-on ("primitives"))
               ;; ... and so on as you build it out.
               ))

(defsystem "bitcoin-lisp/consensus/test"
  :description "Test suite for :bitcoin-lisp/consensus."
  :depends-on ("bitcoin-lisp/consensus" #:fiveam)
  :pathname "test/consensus/"
  :components ((:file "package")
               (:file "smoke-test" :depends-on ("package"))))
EOF

cat > src/consensus/package.lisp <<'EOF'
(defpackage :bitcoin-lisp/consensus
  (:use :cl)
  (:export
   ;; Placeholder — fill in as the API grows. See doc 16.
   #:make-consensus-context))
EOF

cat > test/consensus/package.lisp <<'EOF'
(defpackage :bitcoin-lisp/consensus/test
  (:use :cl :fiveam :bitcoin-lisp/consensus))
EOF

cat > test/consensus/smoke-test.lisp <<'EOF'
(in-package :bitcoin-lisp/consensus/test)

(def-suite consensus-smoke)
(in-suite consensus-smoke)

(test sanity
  "The Lisp toolchain loads, the package compiles, and FiveAM runs."
  (is (= 4 (+ 2 2))))
EOF

git add .
git commit -m "Initialize bitcoin-lisp/consensus skeleton"
```

Link the docs repo for cross-reference (optional):

```sh
# Convention: docs at ~/projects/bitcoin-lisp-docs; impl at ~/projects/bitcoin-lisp.
ls ~/projects/bitcoin-lisp-docs/.upstream-ref      # at the docs-repo root
ls ~/projects/bitcoin-lisp/bitcoin-lisp.asd
```

Tell ASDF about both trees (already done by the Lem `init.lisp` above):

```sh
mkdir -p ~/.config/common-lisp/source-registry.conf.d
cat > ~/.config/common-lisp/source-registry.conf.d/bitcoin-lisp.conf <<'EOF'
(:tree "/Users/rob/projects/bitcoin-lisp/")
EOF
```

Now ASDF finds `bitcoin-lisp/consensus` anywhere on the system without
copying or symlinking.

---

## Verification

A 30-second end-to-end check.

```sh
sbcl <<'EOF'
;; 1. Quicklisp resolves cffi.
(ql:quickload :cffi :silent t)

;; 2. CFFI sees libsecp256k1.
(cffi:define-foreign-library libsecp256k1
  (:darwin "libsecp256k1.dylib")
  (:unix   "libsecp256k1.so")
  (:windows "libsecp256k1.dll"))
(cffi:use-foreign-library libsecp256k1)
(cffi:defcfun "secp256k1_context_create" :pointer (flags :uint))
(cffi:defcfun "secp256k1_context_destroy" :void (ctx :pointer))
(let ((ctx (secp256k1-context-create #x101))) ; SECP256K1_CONTEXT_VERIFY
  (assert (not (cffi:null-pointer-p ctx)))
  (secp256k1-context-destroy ctx))
(format t "libsecp256k1 OK~%")

;; 3. CFFI sees LevelDB.
(cffi:define-foreign-library libleveldb
  (:darwin "libleveldb.dylib")
  (:unix   "libleveldb.so")
  (:windows "leveldb.dll"))
(cffi:use-foreign-library libleveldb)
(cffi:defcfun "leveldb_major_version" :int)
(cffi:defcfun "leveldb_minor_version" :int)
(format t "LevelDB ~D.~D OK~%"
        (leveldb-major-version) (leveldb-minor-version))

;; 4. The bitcoin-lisp ASDF system loads.
(asdf:load-system :bitcoin-lisp/consensus)
(format t "bitcoin-lisp/consensus loads OK~%")

;; 5. The test suite runs.
(asdf:load-system :bitcoin-lisp/consensus/test)
(5am:run! 'bitcoin-lisp/consensus/test::consensus-smoke)

(sb-ext:exit)
EOF
```

Expected output ends with:

```
libsecp256k1 OK
LevelDB 1.23 OK         ; or whichever version Homebrew/apt gave you
bitcoin-lisp/consensus loads OK
Running test suite CONSENSUS-SMOKE
 Running test SANITY .
 Did 1 check.
    Pass: 1 (100%)
    ...
```

If any step fails, the table below covers the common cases.

| Symptom | Likely cause | Fix |
|---------|--------------|-----|
| `Unable to load any of: …libsecp256k1…` | Library not on the dynamic loader path. | `export DYLD_LIBRARY_PATH="$(brew --prefix)/lib:$DYLD_LIBRARY_PATH"` (macOS) or `LD_LIBRARY_PATH` (Linux). Better: install via your package manager so the path is automatic. |
| `Unable to load foreign library "libsecp256k1"` on macOS Apple Silicon | Homebrew lives under `/opt/homebrew/lib`. | Same — set `DYLD_LIBRARY_PATH` to include `/opt/homebrew/lib`. |
| `Component "bitcoin-lisp/consensus" not found` | ASDF doesn't know where to look. | Confirm `~/.config/common-lisp/source-registry.conf.d/bitcoin-lisp.conf` exists with the right path; or `(asdf:initialize-source-registry '(:source-registry (:tree "/path") :inherit-configuration))` in `~/.sbclrc`. |
| `Package FIVEAM does not exist` | FiveAM not installed. | `(ql:quickload :fiveam)` from a REPL once. |
| Lem won't start | Often a curses/terminal issue. | Try the SDL2 build: `make sbcl-sdl2 && make install`. |

---

## Daily workflow

Inside Lem:

1. Open `~/projects/bitcoin-lisp/src/consensus/serialization.lisp` (or
   whichever file you're working on).
2. `M-x slime-repl` (or its keybind) opens a REPL.
3. `C-c C-k` to compile-and-load the file you just opened.
4. Edit a function. `C-c C-c` on the form to recompile just that
   function — no need to reload everything.
5. Switch to the REPL buffer, call the function, inspect results.
6. `M-.` to jump to symbol definitions; `M-,` to come back.
7. When something throws an error, Lem drops you into a debugger buffer
   listing restarts. `0`, `1`, `2`… picks a restart. `v` (or `M-.`) on a
   frame jumps to the source line.

This loop — edit, recompile, test in REPL, debug interactively — is
the productivity case for CL. Treat it as the unit of work, not
file-save-rerun.

---

## Optional: Roswell (CL version manager)

Roswell is to CL what `nvm` is to Node.js. Worth installing if you want
to:

- Run a Lisp script directly: `ros script.ros`.
- Test against multiple SBCL versions in parallel.
- Share dev-tool installation across machines via `qlot install`.

```sh
# macOS
brew install roswell
ros setup
ros install lem-project/lem

# Daily use
ros run                  # drops to an SBCL REPL with Quicklisp loaded
ros install <github-user>/<repo>   # install a CL CLI tool
```

If you do install Roswell, point Lem at its SBCL:

```lisp
;; ~/.lem/init.lisp addition
(setf lem-lisp-mode:*default-lisp-implementation* :roswell)
```

---

## Alternative editors

The pseudocode in `subsystems/*.md` is editor-neutral. If Lem doesn't
click, any of these are first-class CL environments:

- **Emacs + SLIME** (or **Sly**). The classic. `M-x slime`, identical
  workflow to Lem. Steeper learning curve if you don't already know
  Emacs.
- **VS Code + Alive**. The "modern" option. Connects to SBCL via the
  Swank protocol. Less mature than SLIME but functional.
- **Vim + Vlime / Slimv**. The minimal option. Vlime is a Swank client
  for Vim; Slimv is a heavier full SLIME port.
- **Atom / Pulsar + atom-slime**. Lightly maintained but works.
- **CLion + ALive plugin**. Not great. CLion's C-leaning UX doesn't
  win much over VS Code+Alive.

What matters in any choice: the REPL is connected to your editor and
you can recompile a single function from the source buffer. If that
loop works, the rest is preference.

---

## What's next

1. Read [`../README.md`](../README.md) for the documentation set's scope.
2. Read [`../subsystems/00-overview.md`](../subsystems/00-overview.md) for the
   node lifecycle and threading model.
3. Read [`../subsystems/16-kernel-ipc.md`](../subsystems/16-kernel-ipc.md) for
   the consensus package boundary that informs the ASDF layout above.
4. Start implementing: doc 01 (serialization) is the bottom of the
   dependency stack and the right first target. Its "Algorithms (Lisp
   pseudocode)" section drops in nearly verbatim as
   `src/consensus/serialization.lisp`.
