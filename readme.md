# conslib

This library contains shared Common Lisp code used by `consutils` (Lisp clones
of GNU coreutils programs), `cons-grep` and `cons-sed`, also written in Common
Lisp.

It isn't meant as a general-purpose library, such as Alexandria or Serapeum, but
is a product of refactoring out code from a bunch of programs. As such, it is
not documented as a standalone library (read the doc strings and look at
packages.cl).

It serves similar purpose as Gnulib serves to coreutils, however, it is not
modeled on Gnulib, and the code is not converted, nor does it follow Gnulib
organisation, albeit some of the algorithms implemented by Gnulib are present
here by necessity. I haven't used Gnulib either, more than as necessary
reference to make applications behave similarly to their GNU counterparts in
some cases, but the code has nothing to do with theirs. In other words code here
is just what raised naturally by coding each app and sharing code between apps.

With that said, if you find something useful, feel free to use it in other
programs.

Currently, there are ~40+ of coureutils tools implemented, so that is lot of
code that potentially uses lots of memory. I have tried to separate systems
so the programs can load only the code that is actually needed. That results in
somewhat big number of systems to load, but unless you want to code your own
utility or add in missing ones (please do!), you don't have to worry about all
these systems. They are loaded automatically as needed by each application. Each
system, for example `conslib/common`, `conslib/io` and so on has a corresponding
package `conslib.common`, `conslib.io` (all defined in `conslib.asd`). They are listed below:

- `conslib/common`   - system calls, file status, quoting, locales, errors, signals
- `conslib/cli`      - only for a command line apps: `define-main`, the option
                       scanner, `--help` and `--version`
- `conslib/spawn`    - spawning processes from a multithreaded image
- `conslib/time`     - time formatting as GNU date does it
- `conslib/io`       - `full-write`, `full-writev`, `full-pread`, `copy-fd-range`, `copy-plain`, `stream-fd-lines`, pipes, aligned buffers
- `conslib/lastn`    - finding or holding back the last lines or bytes of an input,
                       for `head` and `tail`; needs `cons-re`
- `conslib/pool`     - a thread pool
- `conslib/util`     - helpers for the programs
- `conslib/duration` - durations and their parsing
- `conslib/terminal` - terminal size and modes
- `conslib/utmp`     - the utmp record parser
- `conslib/selinux`  - SELinux contexts

## Requirements

Currently this is Linux and SBCL only library, it is a hard requirement. Lots of
internal SBCL is used along VOPs and inlined assembly were needed.

Library-wise you will need a small library of mine called
[character-classes](https://github.com/amno1/character-classes) and ASDF to
build it.

## Using it

Put this directory where ASDF finds it, and `(asdf:load-system "conslib/common")`,
for example.

## Tests

```sh
make test
```

`tests/test-quoting.lisp` is not in `make test`: it already fails 14 cases on
non-ASCII names.

`tests/gnu-test.cl` is the helper the tests use to compare with the GNU
programs. The tests of `consutils` and `sed` load it from here.

## License

GPLv3 or later, see `LICENSE`.
