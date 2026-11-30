# nghttp2 1.71.0 - the Windows DLLs of RAL's NgHttp2 engine

Only the library (`libnghttp2`), no apps. `NgHttp2RAL` (binding
`src/bindings/nghttp2.pas`) loads `libnghttp2-14.dll` from beside the executable.

| Folder | Library | SHA-256 of the library |
|---|---|---|
| `windows_x64` | `libnghttp2-14.dll` (183 KB, PE32+) | `96122f01e02fb42fbd2fc518efb0704d2809cadac1e00db473c9066c4c5792a1` |
| `windows_x86` | `libnghttp2-14.dll` (171 KB, PE32) | `28780bac317b4c2c16ed849e74fac098d3635bbfc557b846a6c28ef08b9befe0` |

## How they were built

- Source: `nghttp2-1.71.0.tar.xz` from the GitHub release `nghttp2/nghttp2` v1.71.0,
  SHA-256 `c0f55121d88650e4b9227aec28cebaf664d2417ca60fe70be0f8d38829f52116`
  (the value in the release's `checksums.txt`).
- Toolchain: llvm-mingw 20261117 (`mstorsjo/llvm-mingw`,
  `llvm-mingw-20261117-msvcrt-ubuntu-22.04-x86_64.tar.xz`), cross-compiled on Linux
  with CMake 3.28, `x86_64-w64-mingw32` and `i686-w64-mingw32`.
- CMake: `-DCMAKE_BUILD_TYPE=Release -DENABLE_LIB_ONLY=ON -DBUILD_SHARED_LIBS=ON
  -DBUILD_STATIC_LIBS=OFF -DENABLE_DOC=OFF -DWITH_LIBXML2=OFF -DWITH_JEMALLOC=OFF`,
  linked with `-Wl,--strip-all`. No libev, OpenSSL or jansson.
- Imports only `KERNEL32.dll` and `msvcrt.dll` (the msvcrt flavour of llvm-mingw, so
  no Universal CRT is needed); exports are the plain C names (cdecl).

## Licence

nghttp2 is MIT-licensed; this notice must travel with the DLL:

    The MIT License

    Copyright (c) 2012, 2014, 2015, 2016 Tatsuhiro Tsujikawa
    Copyright (c) 2012, 2014, 2015, 2016 nghttp2 contributors

    Permission is hereby granted, free of charge, to any person obtaining
    a copy of this software and associated documentation files (the
    "Software"), to deal in the Software without restriction, including
    without limitation the rights to use, copy, modify, merge, publish,
    distribute, sublicense, and/or sell copies of the Software, and to
    permit persons to whom the Software is furnished to do so, subject to
    the following conditions:

    The above copyright notice and this permission notice shall be
    included in all copies or substantial portions of the Software.

    THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
    EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
    MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
    NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE
    LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION
    OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION
    WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
