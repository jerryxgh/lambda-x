# Alacritty small circle font backup

The four local `MenloSmallCircles-*.ttf` files contain the regular, bold,
italic, and bold italic faces used by `../alacritty.toml`. The faces are
derived from the macOS copies of Menlo and Zapf Dingbats. The circle glyphs
cover U+278A through U+2793.

To restore the local backup on macOS, copy the four font files to
`~/Library/Fonts/` before opening Alacritty with the backed-up configuration.
The binary files are kept in this directory as a local backup and ignored
by Git.
