# Video: how to share a confidential table

This video introduces masque in 17 minutes. The main example is a
clinical trial with 128 patients. A second example, 46 air quality
stations on a map, shows how masque moves locations to make them harder
to identify.

It includes the R code, with every argument of
[`mask()`](https://max578.github.io/masque/reference/mask.md), and the
formulas behind the Gaussian copula and the moved locations. It also
shows how to estimate the power of a study by simulation from clones.

[Download the video (MP4, 32
MB)](https://max578.github.io/masque/video/masque_intro.mp4)

The video has English captions, which you can switch on in the player.

A clone is for developing code. It still contains some information about
the real data. It does not guarantee privacy and should not be
published.

To try masque on a table, start with
[`vignette("getting_started", package = "masque")`](https://max578.github.io/masque/articles/getting_started.md).
The confidentiality article,
[`vignette("confidentiality", package = "masque")`](https://max578.github.io/masque/articles/confidentiality.md),
explains what a clone discloses.
