# The library

`code/library` is what yogi draws documents with, written from scratch in
Common Lisp: no outside library, no GTK, and no yogi in it. The ASDF
system is `yogi/library`. Each file has its own package, named
`yogi/library/<file>`, and nothing in it imports a yogi package, so that
any part can leave for a repo of its own one day. Dependencies point one
way: yogi uses the library, never the other way round.

## What is there

| File                | Has                                                  |
| ------------------- | ---------------------------------------------------- |
| `matrix.lisp`       | affine transforms, six doubles, as PDF has them      |
| `path.lisp`         | outlines of lines and cubic curves, in typed arrays  |
| `canvas.lisp`       | the drawing protocol, colors, strokes, images        |
| `inflate.lisp`      | DEFLATE and zlib, with a table look up for each code |
| `pdf-object.lisp`   | PDF objects, and the lexer of files and pages        |
| `pdf-filter.lisp`   | ASCIIHex, ASCII85, LZW, RunLength, Flate, predictors |
| `pdf-file.lisp`     | the table, objects, object streams, repair, streams  |
| `pdf-page.lisp`     | the page tree, boxes, turns, the content of a page   |
| `pdf-function.lisp` | functions of types 0, 2, 3 and 4 (calculator)        |
| `pdf-color.lisp`    | color spaces, changed to RGB                         |
| `pdf-image.lisp`    | image samples, masks, DCT and CCITT decoders         |
| `pdf-shading.lisp`  | shadings of types 1 to 7, drawn as pictures          |
| `pdf-crypt.lisp`    | the standard security handler, revisions 2 to 6      |
| `digest.lisp`       | MD5, SHA-256, SHA-384, SHA-512                       |
| `cipher.lisp`       | RC4, AES of 128, 192 and 256 bits, chaining mode     |
| `jpeg.lisp`         | baseline and progressive JPEG, any sampling, CMYK    |
| `ccitt.lisp`        | CCITT fax: Group 3 (1D, 2D) and Group 4              |
| `pdf-content.lisp`  | the operators of a page, patterns, run on a canvas   |
| `truetype.lisp`     | sfnt files: tables, cmap, widths, glyph names, glyf  |
| `cff.lisp`          | CFF fonts: Type 2 outlines, charsets, CID keyed      |
| `type1.lisp`        | Type 1 fonts: eexec, charstrings, seac, flex         |
| `glyphlist.lisp`    | the Adobe Glyph List, uniXXXX names, suffixes        |
| `pdf-encoding.lisp` | Standard, WinAnsi, MacRoman, Symbol, ZapfDingbats    |
| `pdf-font.lisp`     | fonts of PDF: simple, Type 0, Type 3, stand ins      |

## What is planned

| Part              | Is                                                |
| ----------------- | ------------------------------------------------- |
| cl-raster         | scanline rasterizer with antialiasing, a backend  |
| fonts             | now: TrueType, CFF, Type 1, PDF fonts. Next:      |
|                   | predefined CJK CMaps, vertical text               |
| PDF reader        | now: files, pages, content streams, colors,       |
|                   | images, text, shadings, patterns, encryption with |
|                   | the empty password, DCT and CCITT images. Next:   |
|                   | JBIG2, JPX, soft masks, blend modes, strokes with |
|                   | patterns (now one flat color)                     |
| PDF writer        | print to PDF, a backend that writes a page        |
| Markdown layout   | the preview, laid out and drawn through a canvas  |

The preview and the print to PDF use WebKit until those parts can take
their place; the canvas is the seam that lets each be changed alone.

## The canvas

Everything that draws a document ends in calls to a few generic functions
of a `canvas`. A backend is a class with the methods.

| Function         | Does                                              |
| ---------------- | ------------------------------------------------- |
| `canvas-save`    | keeps the transform and the clip                  |
| `canvas-restore` | brings them back                                  |
| `canvas-concat`  | puts a matrix on the transform, as `cm` of PDF    |
| `canvas-clip`    | holds what is drawn to the inside of a path       |
| `canvas-fill`    | fills a path, by `:nonzero` or `:even-odd`        |
| `canvas-stroke`  | draws the line of a path, as a `stroke` says      |
| `canvas-image`   | draws a picture in the unit square                |

Space is that of PDF, the y axis going up. Text has no call of its own:
the outlines of the glyphs are paths, and they are filled. A backend never
has to know a font. If a backend one day draws text itself, a method is
added to the protocol then.

`recording-canvas` draws nothing and keeps what it was told, as lists,
which is how the tests look at what a reader of documents did.

## Tests

The tests are in `tests/library`, in the suite `library-suite`.

## Bundled fonts

`data/fonts` holds Liberation Sans, Serif and Mono, each in regular, bold,
italic and bold italic, under the SIL Open Font License (see
`LICENSE-Liberation.txt`). They stand in for the standard 14 fonts of PDF
that a file does not embed, as they have the same metrics as Helvetica,
Times and Courier.

The glyph list is the one of Adobe, under the Apache License 2.0. The
encodings of Symbol and ZapfDingbats, and their widths, come from the AFM
files of Adobe for those fonts. A font that is not embedded is drawn with
Liberation, and Symbol with a system font that has the characters; the
ornaments of ZapfDingbats are not drawn, as no font here has them.
