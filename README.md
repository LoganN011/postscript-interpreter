# PostScript Interpreter

A PostScript interpreter written in Haskell. It can run `.ps` and `.eps` files from the command line to produce SVG output, or open them in a Gloss GUI side-by-side with reference images.

## Requirements

- GHC and Cabal (built with GHC 9.10.3 / `GHC2021`)
- OpenGL / GLUT system libraries (for `gloss` in the GUI)
- Ghostscript (`gs`) if you want to run the differential test suite

## Building

From the `postscript-interpreter/` directory:

```bash
cabal build all
```

## Usage

### CLI (SVG Output)

Run a `.ps` or `.eps` file and print the first page's SVG to stdout:

```bash
cabal run postscript-interpreter -- test/working_graphics/peano.ps
```

Write SVG output to a file or directory (multi-page documents are saved as `<name>_1.svg`, `<name>_2.svg`, etc.):

```bash
cabal run postscript-interpreter -- test/working_graphics/FractalArrows.ps -o out/
```

Render a specific page:

```bash
cabal run postscript-interpreter -- test/working_graphics/FractalArrows.ps --page 2 -o page2.svg
```

### GUI (Side-by-Side Viewer)

Launch the GUI across the default test directories (`test/working_graphics` and `test/Examples`):

```bash
cabal run postscript-gui
```

Or pass a specific file or directory:

```bash
cabal run postscript-gui -- test/working_graphics/peano.ps
```

**Controls:**
- `Left` / `Right` arrows: previous / next test
- `Up` / `Down` arrows: previous / next page
- Left-click drag: pan
- Mouse wheel: zoom
- `Space` or `0`: reset pan and zoom
- `R`: reload the current test
- `Q` or `Esc`: quit

## Running Tests

```bash
cabal test
```

The test suite runs QuickCheck property tests, PostScript integration programs (`test/programs/`), and Ghostscript differential tests (`test/output_tests/`).

## Project Layout

- `src/PostScript/` — Lexer (`Lexer.hs`), evaluator (`Evaluator.hs`), state/environment (`Types.hs`, `Environment.hs`), and built-in operators (`Primitives/`).
- `app/Main.hs` — CLI entry point that renders PostScript to SVG.
- `app-gui/` — Gloss-based GUI (`Main.hs`, `GlossRender.hs`, `ImageLoader.hs`, `TestBrowser.hs`, `Types.hs`).
- `test/` — QuickCheck/differential test suite (`Spec.hs`) and sample `.ps`/`.eps` files.


