# Silver logo

The mark is a Bohr model of the silver atom (Ag, atomic number 47): a nucleus
labelled "Ag" and five rings carrying 2, 8, 18, 18 and 1 electrons. The single
outer electron sits at the upper right, slightly larger. The wordmark is
"SılVER" (short dotless ı, tall l). Everything outside the mark is transparent.

![Logo kit preview](preview.png)

| File | Use |
| --- | --- |
| `svg/atom-{ink,black,white,silver}.svg` | Main mark, 128 px and up |
| `svg/atom-*-medium.svg` | Around 64 px: all 47 electrons, heavier strokes, no "Ag" label |
| `svg/atom-*-small.svg` | 16–48 px: nucleus, inner ring, outer ring with the valence electron |
| `svg/badge-color.svg` | The mark stamped into a square silver billet |
| `svg/badge-{ink,black,white}.svg` | One-colour badge |
| `svg/icon-color.svg`, `svg/icon-tile.svg` | App icons (silver square, navy tile), with `-medium` and `-small` versions |
| `svg/wordmark-{ink,black,white,silver}.svg` | Wordmark |
| `svg/wordmark-plain-*.svg` | Wordmark in plain capitals, "SILVER" |
| `svg/lockup-{light,dark,black,white}.svg` | Mark and wordmark side by side |
| `svg/lockup-stacked-*.svg` | Mark above the wordmark |
| `svg/lockup-plain-{light,dark}.svg` | Side-by-side lockup with the plain wordmark |
| `png/` | PNG renders at 16 to 1024 px (each size uses the right variant), or @2x and @4x for lockups |
| `favicon.ico` | 16, 32 and 48 px, from `icon-color-small` |
| `source/` | Scripts that generate the SVGs, PNGs and preview |

`light` and `ink` files are for light backgrounds. `dark` and `silver` files
are for dark backgrounds.

## Font

The wordmark is set in **Inter Display SemiBold** (Inter 4.0 by Rasmus
Andersson) with +0.045 em tracking; the nucleus label uses Inter Display Bold.
Inter is licensed under the **SIL Open Font License 1.1**
(https://openfontlicense.org). All text is converted to outlines, so the SVGs
render without the font installed.

## Colours

Ink `#1B2130`, dark-mode text `#C9CED7`, mark silver gradient `#EEF1F5` →
`#9AA2B0`, billet gradient `#F4F6F9` → `#CBD0D8` → `#A3AAB7`, badge stamp
`#4A5162`, icon stamp `#3E4555`.

## Rebuilding

`python3 source/gen.py <out>` writes `<out>/svg`, `python3 source/render.py <out>`
writes `<out>/png` and `<out>/favicon.ico`, and `python3 source/preview.py <out>` writes `<out>/preview.png`.
They need fonttools, uharfbuzz, cairosvg, Pillow and the Inter OTF fonts.
