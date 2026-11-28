# Epistemic Network Analysis of PBL Discussions

R code for the analysis in my master's thesis at the University of Eastern Finland. It uses
**Epistemic Network Analysis (ENA)** with the [`rENA`](https://cran.r-project.org/package=rENA)
package to study how medical students build knowledge together in online
**problem-based learning (PBL)** discussions.

📄 Thesis: <https://erepo.uef.fi/handle/123456789/24225>

## What the analysis does

Each discussion post was coded for the kinds of contributions students make. ENA looks at
which of these codes appear together within a moving window of posts and draws them as a
network, so you can compare how different groups and students connect ideas.

**Codes used**

| Category | Codes |
| --- | --- |
| Questions | Open, Critical, Verification |
| Responses | Statement, Argument, Acceptance |
| Sharing | Info. & materials |
| Construction | Argument, Evaluation |
| Other | Socializing, Task management |

**Steps in `ENA-Analysis.R`**

1. Load the coded discussion data from an Excel file (a file picker opens).
2. Use `course`, `groupid` and `username.y` as units and conversations.
3. Accumulate code co-occurrences with a window of 10 posts (`ena.accumulate.data`) and build
   the ENA set (`ena.make.set`).
4. Plot the mean network for each of two PBL groups (865 and 866) and a difference network
   comparing them.
5. Plot networks for two individual students and the difference between them.

## Requirements

- [R](https://www.r-project.org/) 4.x (RStudio recommended)
- Packages: `rENA` and `readxl`

```r
install.packages(c("rENA", "readxl"))
```

## Running it

1. Open `ENA-Analysis.R` in RStudio (or start R in this folder).
2. Run the script, for example with `source("ENA-Analysis.R")`.
3. When the file picker opens, choose your coded Excel file.

The plots show up in RStudio's Viewer.

### Input data

The original discussion data is not included because it contains student data. To run the
script on your own data, use one row per post with at least these columns:

- `course`, `groupid`, `username.y`
- one column per code, holding `1` if the post has that code and `0` if not:
  `Q. Open`, `Q. Critical`, `Q. Verification`, `R. Statement`, `R. Argument`,
  `R. Acceptance`, `S. Info. & materials`, `C. Arg.`, `C. Evaluation`, `OT. Socializing`,
  `PI. Task Management`

The group IDs (`865`, `866`) and student IDs in the script are specific to the thesis data.
Change them to match yours.
