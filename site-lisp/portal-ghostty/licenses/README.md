# Portal-Ghostty third-party notices

Portal-Ghostty is derived from Portal and licensed under GPL-3.0-or-later.
The distribution includes the [Portal license](LICENSE). In the source tree,
that file lives at the [package root](../LICENSE).

The following notices are from Portal's inventory for its native module and
Ghostty resource bundle.

| Component | Version | License | Shipped in | Notices |
| --- | --- | --- | --- | --- |
| DisplayLink | 3.0.1 | MIT | portal.dylib | [LICENSE](displaylink/LICENSE) |
| FreeType | 2.13.2 | FTL (FreeType is FTL or GPL-2.0-or-later); BDF and PCF drivers under X11-style terms; gzip module under Zlib | portal.dylib (in libghostty.a) | [LICENSE.TXT](freetype/LICENSE.TXT), [FTL.TXT](freetype/FTL.TXT), [bdf-README](freetype/bdf-README), [pcf-README](freetype/pcf-README) |
| Ghostty | 042b16b6146ada29877dfeeea9f286889e4adeb1 (1.4.1-dev), with libghostty-spm's patches | MIT | portal.dylib (libghostty.a from libghostty-spm's upstream.042b16b6146a GhosttyKit.xcframework) | [LICENSE](ghostty/LICENSE) |
| Highway | 66486a10623fa0d72fe91260f96c892e41aceb06 | Apache-2.0 OR BSD-3-Clause | portal.dylib (in libghostty.a) | [LICENSE](highway/LICENSE), [LICENSE-BSD3](highway/LICENSE-BSD3) |
| JetBrains Mono font | 2.304 | OFL-1.1 | portal.dylib (Ghostty's embedded fallback font) | [OFL.txt](jetbrains-mono/OFL.txt) |
| Oniguruma | 6.9.9 | BSD-2-Clause | portal.dylib (in libghostty.a) | [COPYING](oniguruma/COPYING) |
| Symbols Nerd Font | 3.4.0 | MIT; glyphs under CC-BY-4.0, Apache-2.0, OFL-1.1, MIT and others per license-audit.md | portal.dylib (Ghostty's embedded symbol font) | [LICENSE](nerd-fonts/LICENSE), [license-audit.md](nerd-fonts/license-audit.md), [LICENSE.txt](nerd-fonts/glyphs/codicons/LICENSE.txt), [LICENSE.txt](nerd-fonts/glyphs/font-awesome/LICENSE.txt), [LICENSE](nerd-fonts/glyphs/materialdesign/LICENSE), [LICENSE](nerd-fonts/glyphs/octicons/LICENSE), [LICENSE](nerd-fonts/glyphs/pomicons/LICENSE), [LICENSE](nerd-fonts/glyphs/powerline-extra/LICENSE), [LICENSE.txt](nerd-fonts/glyphs/powerline-symbols/LICENSE.txt), [OFL.txt](nerd-fonts/glyphs/weather-icons/OFL.txt). Glyph licenses from the nerd-fonts v3.4.0 repository; Devicons, IEC Power Symbols, Seti-UI (MIT) and Font Logos (Unlicense) ship no license file there |
| Wuffs | 7411f488fe2e2c205c3d3b3d28638b7356522930 | Apache-2.0 OR MIT | portal.dylib (in libghostty.a) | [LICENSE](wuffs/LICENSE), [LICENSE-APACHE](wuffs/LICENSE-APACHE), [LICENSE-MIT](wuffs/LICENSE-MIT) |
| Zig standard library and compiler-rt | 0.17.0 | MIT | portal.dylib (in libghostty.a) | [LICENSE](zig/LICENSE). The library's embedded Zig version string (builtin.zig_version_string) reads 0.17.0, the version the wrapper's build.yml pins and Ghostty's minimum |
| bash-preexec | as vendored by libghostty-spm 2.2.2026110702 | MIT | portal.bundle resources (bash shell integration) | [LICENSE-bash-preexec.md](bash-preexec/LICENSE-bash-preexec.md) |
| iTerm2-Color-Schemes theme data (GhosttyTheme) | as generated in libghostty-spm 2.2.2026110702 | MIT | portal.dylib | [LICENSE](iterm2-color-schemes/LICENSE). SwiftPM excludes this license from the build products |
| libghostty-spm (GhosttyKit Swift wrapper, terminfo and shell integration) | 2.2.2026110702 | MIT | portal.dylib; portal.bundle resources | [LICENSE](libghostty-spm/LICENSE). Built with Portal's patches in native/patches/libghostty-spm. The bash and zsh integration it ships is the wrapper's own MIT rewrite, not Ghostty's GPL-3.0 originals |
| libpng | 1.6.43 | libpng-2.0 | portal.dylib (in libghostty.a) | [LICENSE](libpng/LICENSE) |
| libvaxis | 6fd944a27fb3d6f596e981076381a3131f2448b4 (0.6.0) | MIT | portal.dylib (in libghostty.a) | [LICENSE](vaxis/LICENSE) |
| libxev | 819ffa180ca20e31c7eded74e2e1aceb1eab557f | MIT | portal.dylib (in libghostty.a) | [LICENSE](libxev/LICENSE) |
| simdutf | 9.0.0 | Apache-2.0 OR MIT | portal.dylib (in libghostty.a) | [LICENSE-APACHE](simdutf/LICENSE-APACHE), [LICENSE-MIT](simdutf/LICENSE-MIT). License files from simdutf v9.0.0; Ghostty vendors the amalgamated source |
| stb_image | 2.28 | MIT OR Unlicense | portal.dylib (in libghostty.a) | [LICENSE](stb/LICENSE). The license block at the end of stb_image.h |
| uucode | ea62149739404a73c202b48a33bf6dd2af4bd9b0 (0.2.0) | MIT; Unicode-3.0 data; MIT UTF-8 decoder by Bjoern Hoehrmann | portal.dylib (in libghostty.a) | [LICENSE.md](uucode/LICENSE.md), [LICENSE_unicode](uucode/LICENSE_unicode), [LICENSE_Bjoern_Hoehrmann](uucode/LICENSE_Bjoern_Hoehrmann) |
| z2d | 8787d71bac42d9aab00428ccb37a4fd453418761 (0.13.2) | MPL-2.0 (with code adapted from Cairo under MPL-1.1, redistributed under MPL-2.0) | portal.dylib (in libghostty.a) | [LICENSE](z2d/LICENSE), [COPYING](z2d/COPYING) |
| zig-objc | 3352c12a868f8787ab71bf2ca6eab9fcfb635c52 | MIT | portal.dylib (in libghostty.a) | [LICENSE](zig-objc/LICENSE) |
| zlib | 1.3.1 | Zlib | portal.dylib (in libghostty.a) | [LICENSE](zlib/LICENSE) |
