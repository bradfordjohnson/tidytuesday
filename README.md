# TidyTuesday

[TidyTuesday](https://tidytues.day) is a weekly data project in the R community where participants dive into real-world datasets, crafting insightful visualizations and analyses. This repository houses my contributions—visuals, code, and explorations from each week’s challenge.

<!--## Visuals-->

<!--Check out my TidyTuesday gallery, where data transforms into compelling stories through creative visualizations!-->

<!--[Explore the Gallery](https://fordjohnson.com/projects/tidytuesday/)-->

## Structure

```text
.
├── scripts/
│   └── tt.py            # CLI for scaffolding weeks, validating, and syncing the gallery
├── tidytuesday/
│   └── YYYY/
│       └── YYYY-MM-DD/
│           ├── code.R
│           ├── image.png
│           └── animated.gif   # optional camcorder playback
└── tidytuesday.qmd      # Standalone Quarto gallery (portable to portfolio)
```

## Usage

```bash
# Scaffold the upcoming Tuesday (or pass YYYY-MM-DD)
python3 scripts/tt.py new
python3 scripts/tt.py new 2026-01-06

# Sync tidytuesday.qmd with week folders (preserving existing titles)
python3 scripts/tt.py gallery

# Validate week folders and tidytuesday.qmd
python3 scripts/tt.py check
```

---

Data Science Learning Community (2024). Tidy Tuesday: A weekly social data project. <https://tidytues.day>
