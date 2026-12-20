# Third-party notices

The Windows ZIP uses GNU MP 6.3.0 through `libgmp-10.dll` from the MSYS2
MINGW64 package revision 2. GNU MP and its use in the combined work are
covered by the GNU Lesser General Public License version 3 or later.
The Ametsuchi code and original examples are available under [MIT](../LICENSE).
The ZIP includes GNU MP's copyright notice and license texts under
`licenses/GNU-MP/`. [GNU MP copying terms](https://gmplib.org/manual/Copying.html) ·
[GNU LGPL 3.0](https://spdx.org/licenses/LGPL-3.0-or-later.html)

## Replace the GNU MP DLL

You may modify GNU MP and reverse engineer the combined work to debug
those modifications. Close the CLI and replace `libgmp-10.dll` alongside
it with an interface-compatible Windows x64 build. Keep the exported
GNU MP 6.3.0 ABI, including 64-bit limbs with zero nail bits, and use the
same filename. Restore the original file to return to the supplied DLL.

The exact corresponding source is included in the Windows ZIP at
`licenses/sources/mingw-w64-gmp-6.3.0-2.src.tar.zst`. It includes the
upstream GNU MP tarball and signature, MSYS2 patches, and the
`PKGBUILD` recipe. In the MSYS2 MSYS shell with `base-devel` and the
GNU MP signing key available, extract the source archive and run this
from the directory containing `PKGBUILD`. [MSYS2 package building](https://www.msys2.org/wiki/Creating-Packages/) ·
[GNU MP releases and signing key](https://gmplib.org/)

~~~sh
MINGW_ARCH=mingw64 makepkg-mingw -s
~~~

Take `mingw64/bin/libgmp-10.dll` from the resulting MINGW64 binary package.

## Other runtime components

- The Haskell libraries and GHC runtime are linked into `ametsuchi.exe`.
  [haskell.json](windows/haskell.json) lists the package versions and
  declared licenses. The individual notices under `licenses/windows/`
  come from the GHC 9.14.1 source distribution pinned in
  [runtime.json](windows/runtime.json). The same source contains libffi
  3.5.2, which the GHC runtime uses. Its license and header notice are
  included. [GHC 9.14.1 source](https://downloads.haskell.org/ghc/9.14.1/)
- The ZIP copies the MinGW-w64 runtime, headers, winpthreads and LLVM
  compiler-rt terms from the GHC Windows toolchain into
  `licenses/GHC-toolchain/`. [GHC Windows toolchain](https://downloads.haskell.org/ghc/mingw/0.9/)
- The GNU MP DLL uses the MSYS2 MinGW-w64 runtime at revision
  `0605217f5d60257a53ec875e2e4ff36a3e14f825` and was built with GCC
  13.2.0. The corresponding runtime notices and the GCC Runtime Library
  Exception are under `licenses/windows/`. The GNU GPL texts referenced
  there are in the ZIP under `licenses/GNU-MP/`. [MinGW-w64 source](https://github.com/mirror/mingw-w64/tree/0605217f5d60257a53ec875e2e4ff36a3e14f825) ·
  [GCC Runtime Library Exception](https://github.com/gcc-mirror/gcc/blob/releases/gcc-13.2.0/COPYING.RUNTIME)

Windows supplies the system DLLs listed in `BUILD-INFO.json`.
