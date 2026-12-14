# conslib

The shared Common Lisp libraries under `consutils`, `grep` and `sed`: no
programs, only systems that the programs load. The system and package names
still start with `consutils`.

| System | What it holds |
|---|---|
| `consutils-common` | `define-main`, signals, quoting, spawning, errors, ffi |
| `consutils-io` | `full-write`, `full-writev`, pipes, aligned buffers |
| `consutils-pool` | a thread pool |
| `consutils-util` | helpers for the programs |
| `consutils-duration` | durations and their parsing |
| `consutils-terminal` | terminal size and modes |
| `consutils-utmp` | the utmp record parser |
| `consutils-selinux` | SELinux contexts |

## Requirements

- SBCL on Linux, with `sb-posix`.
- `character-classes`, in the directory next to this one.

## Using it

Put this directory where ASDF finds it, and `(asdf:load-system
:consutils-common)`, for example. The programs find it as `../conslib` or
`../../conslib` from their own directories.

## Tests

```sh
make test
```

`tests/test-quoting.lisp` is not in `make test`: it already fails 14 cases
on non-ASCII names.

`tests/test-common.cl` borrows a test helper from `consutils/tests/common`,
so it needs `consutils` next to this directory.

## License

GPLv3 or later, see `LICENSE`.
