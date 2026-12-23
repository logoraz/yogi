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
| `pdf-image.lisp`    | image samples, masks, DCT, CCITT, JBIG2, JPX         |
| `pdf-shading.lisp`  | shadings of types 1 to 7, drawn as pictures          |
| `pdf-crypt.lisp`    | the standard security handler, revisions 2 to 6      |
| `digest.lisp`       | MD5, SHA-256, SHA-384, SHA-512                       |
| `cipher.lisp`       | RC4, AES of 128, 192 and 256 bits, chaining mode     |
| `jpeg.lisp`         | baseline and progressive JPEG, any sampling, CMYK    |
| `ccitt.lisp`        | CCITT fax: Group 3 (1D, 2D) and Group 4              |
| `mq.lisp`           | the MQ arithmetic decoder of JBIG2 and JPEG 2000     |
| `jbig2.lisp`        | JBIG2: generic, refinement, symbol, text, halftone   |
| `jpx.lisp`          | JPEG 2000: JP2 boxes, tiles, EBCOT, 5/3 and 9/7      |
| `stroker.lisp`      | the outline of a stroke: caps, joins, miters, dashes |
| `raster.lisp`       | cl-raster: coverage fills, clips, blends, groups     |
| `pdf-writer.lisp`   | a canvas that writes PDF files                       |
| `pdf-text.lisp`     | the text of a page: reading order, search, boxes     |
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
| Cairo backend     | a canvas for cairo, with the same protocol        |
| Markdown layout   | the preview, laid out and drawn through a canvas  |

What the reader does not do yet, and the writer: JPX files with packed
packet headers (PPM, PPT) fail, and the region of interest value is not
restored; JPX components of unusual sampling follow the reference decoder
only when the image has no offset; the writer keeps pictures without a
filter and writes no text, as the glyphs are paths.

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
| `canvas-blend-mode` | sets the blend mode, until the restore         |
| `canvas-soft-mask`  | sets a mask picture, or none, until the restore |
| `canvas-begin-group`, `canvas-end-group` | draw a transparency group |
|                  | as a whole, with an alpha                         |

The last four have methods that do nothing, for a backend that has only
the normal mode. `raster-canvas` (cl-raster) and `pdf-canvas` do all of
them.

Space is that of PDF, the y axis going up. Text has no call of its own:
the outlines of the glyphs are paths, and they are filled. A backend never
has to know a font. If a backend one day draws text itself, a method is
added to the protocol then.

`recording-canvas` draws nothing and keeps what it was told, as lists,
which is how the tests look at what a reader of documents did.

## Backends

| Class           | File           | Draws                                   |
| --------------- | -------------- | --------------------------------------- |
| `recording-canvas` | `canvas.lisp` | nothing; keeps the calls as lists     |
| `raster-canvas` | `raster.lisp`  | into memory, as floats, smoothed        |
| `pdf-canvas`    | `pdf-writer.lisp` | a page of a PDF file                 |

`make-raster-canvas` takes a width and height in pixels, and
`raster-canvas-image` returns the picture. A writer is made with
`make-pdf-writer`; `pdf-writer-new-page` adds a page, a canvas whose point
is `scale` pixels, and `pdf-writer-write` or `pdf-writer-octets` gives the
file. `render-page` draws a page of the reader on either, so a page can be
copied through the writer.

## Text

`extract-page-text` runs a page for its text only, with no pictures, and
returns a `ptext`: the characters of the page in reading order, each with its
box in points of the page, and the lines. Columns are told apart by white
bands, and ligatures are spelled out. `ptext-search` gives the places of a
query, `ptext-rects` the boxes of a range, one for each line,
`ptext-position-at` the place nearest to a point, and `ptext-word-range` and
`ptext-line-range` the word and the line at a place. `turned-page` gives a page
turned more quarters, which is how the viewer turns a file.

## Tests

The tests are in `tests/library`, in the suite `library-suite`.

## Bundled data

| Path                          | Is                                  | Licence                    |
| ----------------------------- | ----------------------------------- | -------------------------- |
| `data/fonts/Liberation*.ttf`  | stand ins for the standard 14 fonts | SIL OFL 1.1                |
| `data/fonts/DejaVuDingbats.ttf` | the ornaments of ZapfDingbats     | Bitstream Vera and DejaVu  |
| `data/cmaps/*.cmap`           | the predefined CJK CMaps, 141 files | Adobe, BSD 3 clause        |

The licences are in `LICENSE-Liberation.txt`, `LICENSE-DejaVu.txt` and
`LICENSE-Adobe-CMap.txt` next to them. The Liberation fonts have the same
metrics as Helvetica, Times and Courier, so they stand in for the standard
14 fonts of PDF that a file does not embed. The CMaps were converted from
the binary ones of pdf.js into a form that `pdf-font.lisp` reads.

The glyph list is the one of Adobe, under the Apache License 2.0. The
encodings of Symbol and ZapfDingbats, and their widths, come from the AFM
files of Adobe for those fonts. A font that is not embedded is drawn with
Liberation, and Symbol with a system font that has the characters;
ZapfDingbats is drawn with the DejaVu dingbats.
