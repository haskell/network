![GitHub Actions status](https://github.com/haskell/network/workflows/Haskell%20CI/badge.svg)
# [`network`](https://hackage.haskell.org/package/network)

To build this package directly from git, use `cabal build` or `stack build`.
Since version 4.0, there is no `configure` script, and autoconf is not
needed.

## Support Policy

### GHC

Since version 4.0, the `network` package supports GHC 9.4 or later.

### Windows

Since version 4.0, `network` supports only WinIO version 2 on Windows.
WinIO version 2 is GHC's WinIO I/O manager which handles overlapped I/O
exceptions (`__IO_MANAGER_WINIO__` 2), in GHC 9.12.5 or later in 9.12, or
9.14.2 or later.  The threaded RTS is required.  The I/O manager is chosen
by the executable, so link it with

```
ghc-options: -threaded "-with-rtsopts=--io-manager=native"
```

or run it with `+RTS --io-manager=native -RTS`.  With No IO Manager (before
WinIO, `--io-manager=posix`), use `network` 3.2.  Sockets behind a non-IFS
Layered Service Provider, deprecated since Windows 8, are not supported.

Since version 4.0, building this package on Windows needs no MSYS.
To use the `network` package on Cygwin, use `stack`.

## Coding

Use `ccall` for `foreign import` on every OS.

### .hs files

If you need the `HAVE_*` macros, which `HsNetDef.h` defines by OS, put

```
#include "HsNetDef.h"
```

Do not include `HsNet.h` in a `.hs` file.  The C preprocessor of macOS
cannot handle it.

### .hsc files

If you need `#peek`, `#poke` and others, create a `.hsc` file with

```
#include "HsNet.h"
```

`HsNet.h` includes `HsNetDef.h` and necessary C structures.
