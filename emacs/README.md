# Emacs Config

## Setup

Add the following to `~/.config/emacs/init.el` (or `~/.emacs.d/init.el`):

```elisp
(load "~/src/config/emacs/init.el")
```

This loads the repository configuration, which adds `lisp/` to `load-path`, configures packages, loads custom functions, and finally loads `custom.el`.

The active `~/.config/emacs/init.el` also configures the local `bely` package from `~/src/emacs-bely`.

## Structure

- `init.el`: sets Bash as the subprocess shell, initializes package.el, loads `use-package`, and loads the other configuration files.
- `lisp/init-packages.el`: key maps, core Emacs settings, package declarations, hooks, and language tooling.
- `lisp/custom-functions.el`: interactive utility commands and a few mode hooks.
- `lisp/site-config.el`: optional machine/site-specific configuration.
- `custom.el`: settings written by Emacs Customize, including the theme, font, and selected packages.

## Configured functionality

The configuration provides:

- custom file, search, window, navigation, and editing key bindings;
- centralized auto-save files;
- TRAMP SSH behavior;
- completion with Vertico and Orderless;
- Evil, Evil Collection, and Which Key;
- Magit;
- C/C++ formatting with clang-format;
- LSP and Flycheck support;
- Markdown and Rust modes;
- terminal clipboard integration through clipetty; and
- utility commands for timestamps, moving lines, window layouts, file links, and related tasks.

## Startup performance investigation

Measured on 2026-09-02 with GNU Emacs 30.1. Timings vary because the executable, package directory, native-compilation cache, and configuration are on NFS.

### Observations

- A bare batch Emacs process took about 0.6–1.0 seconds of wall time.
- Loading this repository's configuration took about 2.6–4.3 seconds of wall time in repeated batch runs.
- The configuration itself reported about 2.0–3.1 seconds and loaded roughly 369 features.
- `require init-packages` was the largest configuration phase at about 1.2–1.5 seconds.
- `package-initialize` took about 0.35–0.42 seconds in the isolated `-Q` measurements.
- The largest eager package load was Magit, at about 0.65–0.71 seconds cumulatively. Magit pulled in Git Commit, Log Edit, Message/MIME, Transient, Diff, VC Git, and other dependencies.
- TRAMP took about 0.16–0.17 seconds cumulatively.
- Evil took about 0.11–0.12 seconds.
- Smaller eager loads included clang-format, Flycheck, Rust mode, Which Key, Vertico, Orderless, and ANSI Color.
- The package directory contains about 30 package directories and 1,300 Elisp/byte-code files. Package activation must inspect package metadata at startup.
- `init.el`, `lisp/init-packages.el`, and `lisp/custom-functions.el` are loaded from source rather than byte-compiled files.
- There is no `early-init.el`, so the configuration does not temporarily raise the garbage-collection threshold or suppress GUI setup during initialization. Five garbage collections occurred in the measured configuration load.

### Primary causes

1. **Many packages are loaded eagerly.** Several `use-package` declarations have no `:defer`, `:commands`, or equivalent autoload boundary. In particular, Magit is fully loaded even if it is not used during the session.
2. **The files are on NFS.** The Emacs AppImage is on an NFS mount, and the package tree, native-compilation cache, main init file, and repository config are on another NFS mount. Loading hundreds of package files and checking metadata amplifies filesystem latency.
3. **package.el activation has a measurable fixed cost.** The explicit `(package-initialize)` is redundant in a normal modern Emacs startup because package.el activates packages before reading the init file, although package activation itself still has a cost.
4. **The configuration is interpreted from source.** This is a smaller issue than eager Magit loading and NFS latency, but it adds parsing and macro-expansion work.
5. **The Emacs executable is an AppImage accessed over NFS.** This accounts for a meaningful baseline delay before the init file is evaluated.

There was no evidence of a package archive refresh or a synchronous network request during normal configuration loading. `bely` defines synchronous HTTP operations, but it does not perform one merely by being loaded.

### Highest-value improvements

- Defer Magit until `magit-status` or another Magit command is invoked.
- Defer TRAMP until a remote filename is used.
- Defer language-specific packages until their relevant modes are entered.
- Avoid globally loading Flycheck at startup if enabling it from `prog-mode-hook` is acceptable.
- Enable package quickstart or otherwise reduce package.el directory scanning.
- Remove the redundant explicit `package-initialize` after confirming normal, non-`-Q` startup behavior.
- Put the Emacs executable, package directory, and native-compilation cache on local storage when possible; this can matter more than micro-optimizing Elisp on this system.
- Optionally add `early-init.el` to raise `gc-cons-threshold` during startup, restoring it afterward.
- Byte-compile or native-compile stable local configuration after correctness warnings are addressed.

Before changing eager loading, decide which commands and global modes must be available immediately. Deferral usually moves cost to first use rather than eliminating it.
