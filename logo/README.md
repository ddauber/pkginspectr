# pkginspectr logo

Source files for the pkginspectr hex logo. This folder is excluded from the
built package via `.Rbuildignore`. The copy used by the package, README and
pkgdown site is `man/figures/logo.png`.

| File | Use |
|---|---|
| `pkginspectr-logo.svg` | Master file |
| `pkginspectr-logo-print.png` | Print (2072 × 2400 px, about 1200 dpi on a 2 inch sticker) |
| `pkginspectr-logo-small.svg` | Variant without the code texture, for favicons and very small sizes |

The glass effect uses SVG filters, which render correctly in Chrome and Safari
but may be flattened or dropped by other tools (for example Inkscape or
ImageMagick). Use the PNG for print.

## Design notes

- Palette: Tokyo Night. Background `#1a1b26`, border and code `#7aa2f7`,
  comments `#bb9af7`, roxygen `#ff9e64`, blank lines and name `#c0caf5`,
  plain bars `#3b4261`.
- Name: JetBrains Mono ExtraBold, converted to outlines.
