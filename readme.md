# conslib

The shared Common Lisp libraries under `consutils`, `grep` and `sed`: no
programs, only systems that the programs load. The systems are `conslib-common`,
`conslib-io` and so on, and their packages `conslib.common`, `conslib.io`.

| System | What it holds |
|---|---|
| `conslib-common` | `define-main`, signals, quoting, spawning, errors, ffi |
| `conslib-io` | `full-write`, `full-writev`, pipes, aligned buffers |
| `conslib-pool` | a thread pool |
| `conslib-util` | helpers for the programs |
| `conslib-duration` | durations and their parsing |
| `conslib-terminal` | terminal size and modes |
| `conslib-utmp` | the utmp record parser |
| `conslib-selinux` | SELinux contexts |

## Requirements

- SBCL on Linux, with `sb-posix`.
- `character-classes`, in the directory next to this one.

## Using it

Put this directory where ASDF finds it, and `(asdf:load-system
:conslib-common)`, for example. The programs find it as `../conslib` or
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
