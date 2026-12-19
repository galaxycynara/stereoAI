# stereoAI

stereoAI is an R package that converts standard 2D photos into 3D red-cyan anaglyphs and side-by-side stereopairs (parallel or cross-eyed) using AI depth estimation via Python.

## Installation

Install the development version of stereoAI directly from GitHub:

```r
# Using pak (recommended)
pak::pak("YOUR_GITHUB_USERNAME/stereoAI")

# Or using remotes
remotes::install_github("YOUR_GITHUB_USERNAME/stereoAI")
```

Use code with caution.

## Setup & Initialization

stereoAI relies on a dedicated Python virtual environment (r-stereo-ai) to run its depth-estimation engine.

## 1. One-Time Python Dependency Setup

Run install_stereo_ai() once after installing the R package to create the Python virtual environment and install required dependencies:

```r
library(stereoAI)
install_stereo_ai()
Use code with caution.
```

## 2. Initialize the Engine (Each Session)

Before processing individual photos, initialize the Python engine once per R session and assign it to an object (e.g., py):

```r
library(stereoAI)
py <- init_stereo_engine()
```

Use code with caution.

## Quick Start


### Process a Single Photo

Pass your initialized py object along with the input and output file paths:

```r
# Render a red-cyan 3D anaglyph (default)
process_single_photo(
  image_path  = "~/Downloads/sample.jpg",
  output_path = "~/Downloads/sample_anaglyph.jpg",
  py          = py
)

# Render a side-by-side parallel stereopair
process_single_photo(
  image_path  = "~/Downloads/sample.jpg",
  output_path = "~/Downloads/sample_stereo.jpg",
  py          = py,
  mode        = "stereopair",
  layout      = "parallel"
)
```
Use code with caution.

### Batch Process a Folder of Photos

Use batch_stereo() to convert an entire directory of images at once (outputs default to a stereo_out subfolder inside input_dir):

```r

batch_stereo(
  input_dir    = "~/Downloads/my_photos",
  mode         = "stereopair",
  layout       = "parallel",   # or "crosseyed"
  max_width    = 2000,
  max_shift_px = 25,
  inpaint      = TRUE
)

```
Use code with caution.

## Key Parameters

* mode: "anaglyph" (red-cyan 3D glasses) or "stereopair" (side-by-side stereo image).
* layout: "parallel" (for standard stereoscopes / parallel viewing) or "crosseyed" (for cross-eyed free-viewing).
* max_shift_px: Controls the strength of the 3D parallax depth effect (default 25).
* inpaint: Fills occluded background pixels revealed by depth shifting (default TRUE).
* save_depth / use_cached_depth: Saves and reuses depth maps so you can re-render different 3D layouts or shift strengths without re-running AI inference.

