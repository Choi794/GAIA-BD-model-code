GBIF Occurrence File Splitting
=============================

## Overview
This script splits the uncompressed GBIF occurrence.txt file into
smaller text files for sequential processing. It reads the input one
line at a time, preserves the original line order, and writes up to
10,000,000 lines per output file.

## System Requirements
- Python 3.12.1 was used for the original GBIF data processing.
- No third-party packages are required.
- The output drive must have enough free space for all split files.
  Their combined size is approximately that of the uncompressed input.

## Input Data Requirements
The input is the uncompressed GBIF occurrence.txt file. The script
reads it as UTF-8 text. The input used in this study was approximately
2.9 TB and contained 2,607,918,193 rows.

Because of its size, the uncompressed occurrence.txt file is not included in this repository. 
To obtain the input file, use the GBIF download cited below.

## Usage
1. Open split_gbif_occurrence.py in a text editor.
2. Set input_file to the full path of your occurrence.txt file.
3. Set output_dir to a new or empty directory with sufficient free
   space. The script creates the directory if it does not exist.
4. Open a terminal in the directory containing the script and run:

   python split_gbif_occurrence.py

Use a new or empty output directory for each run. The script opens
output files in append mode, so rerunning it in the same directory
can append duplicate lines to existing files.

## Output
The script writes numbered text files (1.txt, 2.txt, 3.txt, ...) to
output_dir. Each file contains up to 10,000,000 lines. The last file
may contain fewer lines.

If the input contains a header, it appears only in 1.txt and counts
toward that file's 10,000,000-line limit.

## Reproducibility
Use the same GBIF download and keep chunk set to 10000000 to reproduce
the original split points. The split points depend on the order of
lines in the input file.

## Data Reference
GBIF. GBIF Occurrence Download (2023).
https://doi.org/10.15468/dl.kectcf

## License
This script is released under the MIT License.

## Code Availability
The script for splitting the GBIF occurrence file is available at
https://github.com/Choi794/GAIA-BD-model-code


## Installation and Runtime

No package installation is required. The original analysis was run with Python 3.12.1. The script also runs with Python 3.13.14 and requires only the Python standard library.

For the original analysis, `chunk` was set to `10000000` lines per output
file. Splitting the full 2.9 TB GBIF occurrence file took several days.

For the demo, set `input_file` to `test.txt`, choose a new or empty output
directory, and set `chunk` to `2` lines per output file. The demo completes
in under 5 minutes on a standard desktop computer.
