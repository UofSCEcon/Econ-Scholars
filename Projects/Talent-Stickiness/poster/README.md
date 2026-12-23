# SC Talent Stickiness: tri-fold research poster

48" W x 36" H tri-fold board (12" | 24" | 12" panels), folding at 12" and 36".

## Files

| File | What it is |
|---|---|
| `make_poster.R` | Draws the whole poster in R at full size and saves every file below |
| `sc_talent_stickiness_poster.pdf` | Print file (vector, fonts embedded) |
| `poster_preview.png` | Quick-look preview |
| `poster_fold_check.png` | Preview with the fold keep-out zones shaded in blue (for checking only, not for print) |
| `charts/` | Each poster chart (A-G) on its own, at its exact poster size, as PDF and 300 dpi PNG |

## Rebuild

1. Run [Run.R](../Run.R) first; the poster reads `saved_data/sc_tsi_tables.xlsx`.
2. Open `make_poster.R` in RStudio and click **Source**.

The original [poster PDF](../Results/Poster.pdf) is archived separately. The rebuild uses the workbook and embedded text, including a revised earnings caveat. The
script checks its own layout twice and stops with a message if anything is wrong:

1. **Boxes:** no text block, card or chart within 0.75" of a fold or 0.6" of the board edge,
   and no panel running past the bottom margin.
2. **Pixels:** it rasterises the finished PDF and confirms there is no ink at all in the fold
   zones or the edge margin. This catches anything drawn outside its box, such as a chart label.

The previews (`poster_preview.png`, `poster_fold_check.png`) are made from the PDF itself, so
they show exactly what will print. Extra packages used here: gridtext, systemfonts, png and
pdftools (installed automatically the first time).

The poster uses the free font Inter (rsms.me/inter). If Inter is not installed, the script
falls back to Arial, so text widths change slightly; rerun and check the layout message.

## Changing the size

Edit `W`, `H` and `FOLDS` in section 1 of `make_poster.R`. Text sizes are in points, so a
smaller board will need smaller sizes in `PT`; the layout checks will say what no longer fits.
