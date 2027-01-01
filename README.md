# tmpinvi

Interactive Tabular Matrix Problems via Pseudoinverse Estimation (TMPinvi), a wrapper for the TMPinv commands [`tmpinv`](https://github.com/econcz/stata-tmpinv) and [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2) with options for prior cell information, pre- and postestimation.

[SSC](https://ideas.repec.org/c/boc/bocode/s459294.html) · [Conda](https://anaconda.org/ilyabolotov/stata-tmpinvi) · [Releases](https://github.com/econcz/stata-tmpinvi/releases) · [License](#license)

This page is the help file of the command (`help tmpinvi` in Stata). Underlined letters in the names of options are the shortest abbreviation.

## Contents

[Installation](#installation) · [Requirements](#requirements) · [Syntax](#syntax) · [Description](#description) · [Methods](#methods) · [Postestimation](#postestimation) · [Remarks](#remarks) · [Examples](#examples) · [Stored results](#stored-results) · [Warnings and troubleshooting](#warnings-and-troubleshooting) · [Limitations](#limitations) · [What's new in version 2.1.0](#whats-new-in-version-210) · [What's new in version 2.0.0](#whats-new-in-version-200) · [Author](#author) · [License](#license)

## Installation

From SSC, in Stata:

```stata
ssc install tmpinvi, replace
```

From Conda, in a terminal:

```sh
conda install -c ilyabolotov stata-tmpinvi
```

Then add the folder of the package to the search path of Stata, with the path of the Conda environment in place of `prefix`:

```stata
adopath ++ "prefix/share/stata/ado"
```

Or copy the files of the [latest release](https://github.com/econcz/stata-tmpinvi/releases/latest) into a folder on the `adopath`, e.g., the PERSONAL folder. The version on SSC can be older than the one here.

## Requirements

[`tmpinv`](https://github.com/econcz/stata-tmpinv) (version **2.1.0** or later): Tabular Matrix Problems via Pseudoinverse Estimation (TMPinv), a two-step estimator for underdetermined, ill-posed or structurally constrained allocation problems using least squares and convex optimization, with the Python module **pytmpinv** (version **5.1.0** or later, with **pyclsp** 5.1.0 or later).

[`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2) (version **2.1.0** or later): the same estimator for the special case *α* = 1 (the L2 norm) in Mata.

## Syntax

<pre><b>tmpinvi</b> <i>string</i> [<i>if</i>] [<i>in</i>] [<b>,</b> <i>options</i>]</pre>

| Option | Description |
|:---|:---|
| **Problem definition** | |
| *string* | Model: **full** (any string without digits) – the full model; **# #** – a reduced model with blocks of (*r* − 1) × (*c* − 1) cells, where *r*, *c* ≥ 3 are the given dimensions (edge blocks may be smaller), estimated by block-coordinate (Gauss-Seidel) sweeps. For example, **6 6** gives blocks of 5 × 5 cells. |
| <code><ins>red</ins>uced(<i>#</i>)</code> | Position of the block of a reduced model whose results are loaded into `e()`, from <b>-</b>*n* (the first of *n* blocks) to *n* (the last); a negative position counts from the last block (default **-1**). Also allowed on replay, which calls [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2) unless **python** is specified: after a fit by [`tmpinv`](https://github.com/econcz/stata-tmpinv), replay with **python**. |
| **Solver** | |
| <code><ins>py</ins>thon</code> | Call the Python-based [`tmpinv`](https://github.com/econcz/stata-tmpinv) regardless of **alpha()**. By default, [`tmpinv`](https://github.com/econcz/stata-tmpinv) is called, unless **alpha(1)** is specified, in which case [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2) is called; **python** overrides this rule. |
| `l2` | Call the Mata-based [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2), which solves Step 2 at *α* = 1 (the default *α* of [`tmpinv`](https://github.com/econcz/stata-tmpinv)); an **alpha()** other than **1** is an error. |
| **Right-hand side** | |
| <code>brow(<i>string</i>)</code> | Row totals of **X**, a *varname* or the name of an existing matrix. Required. |
| <code>bcol(<i>string</i>)</code> | Column totals of **X**, a *varname* or the name of an existing matrix. Required. |
| <code>bval(<i>string</i>)</code> | Known cell values, the right-hand side of the rows of **model()**, a *varname* or the name of an existing matrix. Overridden by **ival()**. |
| **Left-hand side** | |
| <code><ins>s</ins>lackvars(<i>string</i>)</code> | Block **S** of the slack coefficients of the totals, a *varlist* or the name of an existing matrix, with one row per row and column total (row totals first) and entries in {**0**, **±1**}, a zero-padded subset of ±**I**: **+1** encodes a "≤" total and **−1** a "≥" total; a total without a slack is an equality (least-squares) row. By default, the slacks are non-negative (see **noslacksign**), so that a total is free on its feasible side and a least-squares row on its infeasible side. Ignored in the reduced model, with a note. |
| <code><ins>mod</ins>el(<i>string</i>)</code> | Block **M** of the model rows, a *varlist* or the name of an existing matrix, with *mp* columns (the cells of **X**, row by row) and the right-hand side **bval()**; it encodes known cell values. In the reduced model, **M** must consist of rows of the identity matrix, i.e. each row selects one cell. Overridden by **ival()**. |
| <code>i(<i>#</i>)</code> | Number of consecutive rows of **X** summed by one row total (default **1**); not supported in the reduced model. |
| <code>j(<i>#</i>)</code> | Number of consecutive columns of **X** summed by one column total (default **1**); not supported in the reduced model. |
| <code><ins>zerod</ins>iagonal</code> | Add the soft model rows *x*ₖₖ = 0 for the diagonal of **X** (least-squares rows). Mutually exclusive with **exactdiagonal**. |
| <code><ins>exact</ins>diagonal</code> | Enforce exact zeros on the diagonal of **X** by the bounds (0, 0) on the diagonal cells; the bounds must admit 0 there. Mutually exclusive with **zerodiagonal**. |
| <code><ins>sym</ins>metric</code> | Average the estimate with its transpose, `e(X)` = (`e(X)` + `e(X)`')/2, after the fit (after the sweeps in the reduced model). It applies to `e(X)` only; for a symmetric model, add symmetry rows to **M** in a full model. |
| **Prior information** | |
| <code>ival(<i>varlist</i>)</code> | Known cell values from the dataset, one variable per column of **X** and one observation per row, read on the estimation sample (also under `by:`). The nonmissing values become **model()** and **bval()**; a missing value is an unknown cell (also with **missingokay**) and does not exclude its observation. Overrides **bval()** and **model()**; ignored if all values are missing. |
| <code><ins>ilower</ins>bound(<i>name</i>)</code> | Lower bounds on the cells from the string scalar *name*, e.g. set by **preestimation()** (also under `by:`; see [**Examples**](#examples)). Overrides **lowerbound()**. |
| <code><ins>iupper</ins>bound(<i>name</i>)</code> | Upper bounds on the cells from the string scalar *name*, as **ilowerbound()**. Overrides **upperbound()**. |
| <code><ins>lower</ins>bound(<i>numlist</i>)</code> | Lower bounds on the cells: a single value for all *mp* cells or one value per cell, row by row. A missing value (**.** or **.a**–**.z**) denotes an unbounded side (**−∞**). The bounds are enforced exactly (block by block in the reduced model). Overridden by **ilowerbound()**. |
| <code><ins>upper</ins>bound(<i>numlist</i>)</code> | Upper bounds on the cells, specified as in **lowerbound()** (a missing value denotes **+∞**). Overridden by **iupperbound()**. |
| <code><ins>replace</ins>value(<i>numlist</i>)</code> | Replacement value (a number or a missing value) for the cells of a full or block model whose bounded Step 1 did not converge and for the cells that violate their bounds by more than **tolerance()**, also after **symmetric**, together with their mirror cells (default **.**). The replaced cells are marked in `e(replaced)`; in the reduced model, a replaced cell sets `e(converged)` to **0** and `e(check_residual)` to missing. Mutually exclusive with **keepestimates**. |
| <code><ins>keep</ins>estimates</code> | Do not replace any cell; `e(replaced)` is a zero matrix. |
| <code><ins>noslacks</ins>ign</code> | Do not require the slacks of **S** to be non-negative (by default, they are if **S** is supplied). Ignored in the reduced model. |
| `scale` | Equilibrate the columns of **AZ** to unit L2 norms and solve both steps in the scaled variables. |
| <code><ins>sweep</ins>limit(<i>#</i>)</code> | Maximum number of block sweeps in the reduced model (default **100**). The sweeps stop when the change of every cell between two sweeps is at most **tolerance()** times its own scale (the larger of \|*x*ᵢⱼ\| and the terms of its smallest row, column or known value) plus a rounding floor, times *q*/(1 − *q*) while they contract slowly by a factor *q* (see [Methods](https://github.com/econcz/stata-tmpinv) in [`tmpinv`](https://github.com/econcz/stata-tmpinv)); otherwise, a note is displayed and the last table is returned (`e(converged)` = **0**). |
| **Estimation (first step)** | |
| <code>r(<i>#</i>)</code> | Number of iterations of the residual-sign refinement of Step 1 (default **1**). In the reduced model with more than one block, only **r(1)** is supported. |
| <code>z(<i>name</i>)</code> | Symmetric idempotent matrix (projector) **Z** on the space of **z** for the Bott-Duffin inverse. By default, **Z** = **I**, i.e. the Moore-Penrose inverse. |
| <code>rcond(<i>real</i>)</code> | Relative cutoff on the singular values of **AZ** (of each block in the reduced model): **0** – the default √(max(rows, columns)·*ε*); **-1** – the value of **tolerance()**; a number in (0, 1) – the cutoff itself (default **0**). |
| <code><ins>tol</ins>erance(<i>real</i>)</code> | Tolerance of the refinement, of the KKT check of Step 1, of the verification of Step 2, of the bound check of **replacevalue()** and of the stopping rule and the check of the sweeps of the reduced model: **-1** – the square root of the machine epsilon; a number in (0, 1) – the tolerance itself (default **-1**). |
| <code><ins>iter</ins>ationlimit(<i>#</i>)</code> | Maximum number of refinement iterations and of active-set passes in Step 1; **0** – **50** (default **0**). |
| **Estimation (second step)** | |
| `nofinal` | Skip Step 2, the convex correction, and return **z** = **ẑ**. |
| <code>alpha(<i>real</i>)</code> | Weight *α* ∈ \[0, 1\] of the Step 2 objective: **0** – Lasso (L1); **1** – Ridge (L2); in between – Elastic Net (default **1**). For [`tmpinv`](https://github.com/econcz/stata-tmpinv); **alpha(1)** selects [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2) unless **python** is specified. |
| <code><ins>solv</ins>er(<i>string</i>)</code> | Name of the CVXPY solver of Step 2, e.g. **clarabel**, **osqp** or **scs**. By default, OSQP is used for *α* = 1 and CLARABEL otherwise, and a failed OSQP solve is retried with CLARABEL; a named solver is not retried. For [`tmpinv`](https://github.com/econcz/stata-tmpinv). |
| <code><ins>cvx</ins>opt(<i>string asis</i>)</code> | Python keyword arguments for the CVXPY solver, e.g. `cvxopt(max_iter=1000)`. For [`tmpinv`](https://github.com/econcz/stata-tmpinv). |
| **Other** | |
| <code><ins>miss</ins>ingokay</code> | Keep the observations with missing values in the variables of **brow()**, **bcol()**, **bval()**, **slackvars()** and **model()** and pass these values as `numpy.nan`. **pytmpinv** and **pyclsp** require finite totals, known values and blocks and stop with an error if a value is missing. For [`tmpinv`](https://github.com/econcz/stata-tmpinv). |
| <code><ins>condtol</ins>erance(<i>real</i>)</code> | Relative singular-value cutoff of the condition numbers (default **1e-14**; a missing value also gives **1e-14**). It is independent of **rcond()**. |
| <code><ins>sa</ins>ving(<i>string</i>)</code> | Path of the `.ster` file of the blocks of a reduced model; by default, each estimation saves its own file in `c(tmpdir)`. For [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2). |
| **Utilities** | |
| <code><ins>pre</ins>estimation(<i>string asis</i>)</code> | A command, or a program defined with `program define` (possibly of several commands), run before the estimation. |
| <code><ins>post</ins>estimation(<i>string asis</i>)</code> | A command or program run after the estimation. |
| `loop` | Run **postestimation()** for each block of a reduced model, with the block loaded into `e()`. Requires a reduced model. |
| <code><ins>g</ins>et(<i>varlist</i>)</code> | Create, update or replace variables from the columns of the fitted table `e(X)`. A single name is expanded to the number of columns of `e(X)`; otherwise, the *varlist* must have exactly that length. Only the observations in `e(sample)` are filled. Under `by:`, new variables are created by the first group and filled by the next ones. With **get()** or `by:`, the data are restored after the estimation: the variables created by **preestimation()** are not kept. |
| `double` | Create the variables as `double`s. Requires **get()**. |
| <code><ins>up</ins>date</code> | Update existing variables: fill only their missing values in `e(sample)`. Requires **get()**. |
| `replace` | Replace existing variables: overwrite their values in `e(sample)`. Requires **get()**. |
| `force` | Allow nonconformable matrices. Requires **get()**. |
| <code><ins>for</ins>mat(<i>%fmt</i>)</code> | Numeric *format* of new variables. Requires **get()**. |

`varname` and `varlist` in <b>brow(</b>***string***<b>)</b>, <b>bcol(</b>***string***<b>)</b>, <b>bval(</b>***string***<b>)</b>, <b>slackvars(</b>***string***<b>)</b>, <b>model(</b>***string***<b>)</b> and <b>get(</b>***varlist***<b>)</b> may not contain time-series operators or factor variables. They are filtered by `[if] [in]`, and observations with missing values are excluded unless **missingokay** is specified; see `tsvarlist` and `fvvarlist`.

`by`, `collect`, `fp`, `rolling`, `statsby` and `xi` are allowed; see `prefix`.

`weight`s are not allowed; see `weight`.

See [**Postestimation**](#postestimation) for features available after estimation.

## Description

`tmpinvi` is a wrapper for [`tmpinv`](https://github.com/econcz/stata-tmpinv) (Python) and [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2) (Mata), which implement Tabular Matrix Problems via Pseudoinverse Estimation (TMPinv), an application of the Convex Least Squares Programming (CLSP) estimator (Bolotov 2025) to allocation problems (AP), or tabular matrix problems (TM) for flow variables. A matrix **X** ∈ ℝᵐˣᵖ is estimated from its known row and column totals, known cells and bounds on the cells. The estimation follows the CLSP 5.1 methodology.

`tmpinvi` takes the prior (known) cells from variables of the dataset (`ival()`) and the bounds from string scalars (`ilowerbound()`, `iupperbound()`), runs user-written programs before and after the estimation (`preestimation()`, `postestimation()`) and can write the fitted table back into the dataset (`get()`, `update`).

## Methods

**The estimator.** The table is estimated by [`tmpinv`](https://github.com/econcz/stata-tmpinv) or [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2): the cells **x** = vec(**X**ᵀ) solve an AP (TM) problem of CLSP, whose constraint rows are the row and column totals and whose model rows select the known cells. CLSP solves it in two steps:

1. **Step 1** finds the best least-squares fit of the totals and known cells, with the bounds on the cells enforced exactly by bounded-variable least squares (BVLS), on the retained system **A**ₖ, i.e. **AZ** with the singular values below the cutoff `rcond()` set to zero.
2. **Step 2** (unless `nofinal`) keeps this fit and selects, among all tables that attain it, the one closest to the unbounded pseudoinverse estimate **ẑ**₀ (`e(zhat0)`) in a Lasso, Ridge or Elastic Net sense (*α*), subject to the bounds.

With `l2` or `alpha(1)` (without `python`), `tmpinvi` calls [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2), which solves the second step in Mata (closed form without active bounds, otherwise a dual semismooth Newton method); otherwise, it calls [`tmpinv`](https://github.com/econcz/stata-tmpinv).

The properties that matter most in practice:

- **Soft totals and known cells, exact bounds.** The totals, the known cells of `ival()` and the rows of `zerodiagonal` are least-squares rows: in an inconsistent system, they are traded off against each other, although an individual row may still be met exactly. Only the bounds on the cells and the signs of the slacks are exact; a hard-constraint mode is not implemented.
- **ρ and residual.** *ρ* (`e(rho)`) is the smallest residual of the retained system **A**ₖ under the bounds; *ρ* = 0 means feasibility within this numerical rank, not that the totals hold exactly. `e(residual)` is the residual on the original rows; it equals *ρ* up to solver accuracy unless singular values were discarded.
- **Defaults and working set.** `rcond(0)` is the cutoff √(max(rows, columns)·*ε*); the condition numbers use `condtolerance()`, not `rcond()`. `e(n_fixed)` counts the final working set of Step 1, not the cells at a bound.
- **Reduced model.** With a reduced model, the table is estimated by block-coordinate sweeps, one block at a time with the others fixed, until the change of every cell is within the tolerance of its own scale (see [Methods](https://github.com/econcz/stata-tmpinv) in [`tmpinv`](https://github.com/econcz/stata-tmpinv)); the totals and known values are then checked (`e(check_residual)`, `e(converged)`). `rcond()` is applied to each block separately, so that the result depends on the partition; the sweeps converge toward a full-problem fit if every block keeps the nonzero singular directions needed for its least-squares update.

The details are in [Methods](https://github.com/econcz/stata-tmpinv) in [`tmpinv`](https://github.com/econcz/stata-tmpinv) and [Methods](https://github.com/econcz/stata-clsp) in [`clsp`](https://github.com/econcz/stata-clsp).

**Prior cells.** `ival()` reads the known cells on the estimation sample: observation *k* of the sample is row *k* of **X**, and the variables are its columns. The nonmissing cells become the model rows (`model()`) and their values the right-hand side (`bval()`); a missing cell is unknown.

**Fitted table and completed data.** `e(X)` is the fitted table: every cell comes from the fit, also the known cells of `ival()`, which are least-squares rows and need not be reproduced exactly. `get()` with new variables or with `replace` writes this fitted table. `get(`*ival vars*`)` with `update` keeps the observed cells and fills only the missing ones: the result is the completed data, which differs from `e(X)` wherever a known cell is not fitted exactly.

A simulation that recovers the true table from its totals and known cells does not show that the data identify the table: in an underdetermined problem, the estimate is the minimum-norm (or *α*-selected) solution among many that fit equally well.

**Sequence.** `tmpinvi` 1) keeps the current `by:` group and runs `preestimation()`; 2) builds `model()`, `bval()` and the bounds from `ival()`, `ilowerbound()` and `iupperbound()`; 3) calls [`tmpinv`](https://github.com/econcz/stata-tmpinv) or [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2); 4) runs `postestimation()` (for every block with `loop`); 5) writes `get()` and restores the data.

## Postestimation

`tmpinvi estat` passes the subcommand to [`tmpinv`](https://github.com/econcz/stata-tmpinv), or with `l2` or `alpha(1)` (without `python`) to [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2). After a fit by [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2), specify `l2`; otherwise, [`tmpinv`](https://github.com/econcz/stata-tmpinv) stops with "results of tmpinv not found". The choice of *α* by cross-validation, `estat cvalpha`, is described in [`tmpinv`](https://github.com/econcz/stata-tmpinv).

Row-deletion correlogram: the total RMSA of the constraint rows and the effect of deleting each of them:<br>`tmpinvi estat corr` \[`,` *options*\]

| Option | Description |
|:---|:---|
| <code><ins>red</ins>uced(<i>#</i>)</code> | Position of the block of a reduced model to use, loaded into `e()`; a negative position counts from the last block (default **-1**, the last block, also after a replay with another **reduced()**). |
| `reset` | Recompute the diagnostics instead of replaying the stored results. |
| <code><ins>thresh</ins>old(<i>real</i>)</code> | If positive, limit the output to the constraint rows with **e(rmsa_i)** ≥ <b>threshold(</b>***real***<b>)</b>. |
| `bar` | Display a vertical bar chart of **e(rmsa_i)** or of the stored result named in <b>matrix(</b>***string***<b>)</b>. For a matrix, a panel of bar charts is produced, with the number of columns set by **ncols(**<b><i>#</i></b><b>)</b>. Mutually exclusive with **hbar**. |
| `hbar` | Display a horizontal bar chart, as **bar**. Mutually exclusive with **bar**. |
| <code><ins>mat</ins>rix(<i>string</i>)</code> | Stored result in e() to graph (default **rmsa_i**). Requires **bar** or **hbar**. |
| <code><ins>ncol</ins>s(<i>#</i>)</code> | Number of columns of the graph panel for a matrix (default **1**). Requires **bar** or **hbar**. |

Bootstrap or Monte Carlo t-test for the mean of the NRMSE:<br>`tmpinvi estat ttest` \[`,` *options*\]

| Option | Description |
|:---|:---|
| <code><ins>red</ins>uced(<i>#</i>)</code> | Position of the block of a reduced model to use, loaded into `e()`; a negative position counts from the last block (default **-1**, the last block, also after a replay with another **reduced()**). |
| `reset` | Draw a new sample instead of replaying the stored results. |
| <code><ins>sample</ins>size(<i>#</i>)</code> | Size of the sample of NRMSE values under H₀ (default **50**). |
| <code>seed(<i>#</i>)</code> | Random seed (default `e(seed)`, initially **123456789**). |
| <code><ins>dist</ins>ribution(<i>string</i>)</code> | Distribution of the simulated **b**: **normal** (standard), **uniform** (on \[−1, 1)) or **laplace** (scale 1) (default **normal**). Used with **simulate**. |
| <code><ins>part</ins>ial</code> | Test the partial NRMSE: in the simulation, the entries of **b**\_C are kept and those of **b**\_M are simulated. |
| <code><ins>sim</ins>ulate</code> | Monte Carlo test: refit the model with simulated right-hand sides **b**. Otherwise, the fitted residuals are resampled (bootstrap) without re-estimation. |
| <code><ins>l</ins>evel(<i>#</i>)</code> | Confidence level (default **95**). |

The results of the test are those of `ttesti` and are stored in `r()`.

## Remarks

[`tmpinv`](https://github.com/econcz/stata-tmpinv) requires a Python 3 installation (Python 3.11 or later, with **pytmpinv** 5.1.0 or later) set with `python set exec`; see `python`. [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2) requires [`clspl2`](https://github.com/econcz/stata-clspl2), which can be installed from SSC with `ssc install`.

For reproducibility across platforms, all CLSP implementations compute the condition numbers from the singular values above the relative cutoff `condtolerance()`·*σ*ₘₐₓ.

The same estimator is available in Python ([pytmpinvi](https://pypi.org/project/pytmpinvi/)), R ([rtmpinvi](https://cran.r-project.org/package=rtmpinvi)), Julia ([TMPinvi.jl](https://github.com/econcz/TMPinvi.jl), a port of rtmpinvi) and MATLAB ([mtmpinvi](https://github.com/econcz/mtmpinvi), which needs the Optimization Toolbox only for *α* &lt; 1). The MATLAB package is also on [MATLAB Central File Exchange](https://www.mathworks.com/matlabcentral/fileexchange/185407-mtmpinvi) and, as `matlab-mtmpinvi`, in the conda channel `ilyabolotov`. Like this command, the Julia and MATLAB ports follow the CLSP 5.1 methodology; their READMEs contain similar examples with their output (examples with random data differ by the random-number generator).

## Examples

```stata
* AP (TM) trade matrix with missing values and a zero diagonal (10
* years × 5 countries), simulated, where EX and IM are export and import
* totals, and confidence intervals are obtained from a
* varying-coefficients model
clear all
local seed = 123456789
set   seed  `seed'

* sample (dataset)
local iso2    "CN DE JP NL US "
local T    =  10
local t0   =  2016
local m    :  word count `iso2'
local p    = `m'
local mn   = `m'*`p'
set obs `=`T' * `: word count `iso2'''
quiet mata: st_addvar("int",  "year")
quiet mata: st_addvar("str3", "iso2")
quiet mata: st_addvar("float",(("EX_":+tokens("`iso2'")), "EX","IM"))
quiet mata:  st_store(., "year", sort(J(`m',1,(`t0'::`t0'+`T'-1)),1))
quiet mata: st_sstore(., "iso2", tokens(`T'*"`iso2'")')
forvalues t = `t0'/`=`t0'+(`T'-1)' {
    local X   "X`t'"
    quiet mata: `X'  =    runiform(`m',`p', 0, 1000  * 1.05^(`t'-`t0'))
    quiet mata:  for (i=1; i<=`m'; i++) `X'[i,i] = 0
    quiet mata:  r   = `=`t'-`t0''*`m'+1::`=`t'-`t0''*`m'+`m'
    quiet mata:           st_store( r, "EX", rowsum(`X') )
    quiet mata:           st_store( r, "IM", colsum(`X')')
    quiet mata:  idx = selectindex( runiform(1,`mn'):>0.5)
    quiet mata: `X'  = vec(`X''); `X'[idx]=J(cols(idx),1,.)
    quiet mata: `X'  = colshape( `X',`p')
    quiet mata:           st_store( r, "EX_":+tokens("`iso2'"), `X')
}
* -- copies of the observed cells (the first pass fills EX_*)
foreach v of varlist EX_* {
    quiet clonevar o`v' = `v'
}

* model and results
* -- Stata variables to be updated
quiet mata:   st_local("g", "g("+invtokens("EX_":+tokens("`iso2'"))+")")
* -- postestimation within by()
local post  "postestimation(print_result)"
program define print_result
    display "observed X:"
    matlist X_obs,  format(%9.4f) nohalf
    display "X_hat: "
    matlist e(X),   format(%9.4f) nohalf
    estat ttest,   samplesize(30)
end
* -- preestimation within by()
local pre   "preestimation(prepare_ci)"
program define prepare_ci
    quiet mata:     st_matrix("X_obs",      st_data(., "oEX_*"))
    quiet mata: _ = invtokens(strofreal(vec(st_data(., "_*_lb")'), "%21.0g")')
    quiet mata:  st_strscalar("lb", _)
    quiet mata: _ = invtokens(strofreal(vec(st_data(., "_*_ub")'), "%21.0g")')
    quiet mata:  st_strscalar("ub", _)
end
* -- prior information, dynamically generated
local pi "ival(EX_*) ilowerbound(lb) iupperbound(ub)"
encode    iso2,   g(iso2id)
order     year      iso2id
local cv  =         invnormal(1 - (1 - c(level)/100) / 2)
foreach   var of    varlist  EX_* {
    quiet reg      `var' c.year##i.iso2id, vce(cluster iso2id)
    quiet predict _`var'_xb, xb
    quiet predict _`var'_se, stdp
    quiet g       _`var'_lb  =  0
    quiet g       _`var'_ub  =  _`var'_xb + `cv' * _`var'_se
    quiet replace _`var'_ub  =  . if  _`var'_ub  < 0
    quiet drop    _`var'_xb     _`var'_se
}
* -- estimation options
local opt "l2 brow(EX) bcol(IM) exactdiagonal"
* -- two-step estimation
forvalues  i=1/2 {
    di as  err "Step `i':"
    bysort year: tmpinvi full,`opt' `pi' `pre' `post' `g' update force
}
* -- clean-up
drop  _EX_* oEX_*

* AP (TM) 4 x 5 table with known row and column sums, 10 known cells
* (ival) and x >= 0: the missing cells are filled (update)
clear
matrix X_true = (0, 0, 4.5, 2.7, 2.1 \ 0, 2.9, 0, 0, 6.2 \ 0, 0, 9.8, 9.9, 1.1 \ 0, 0, 0, 0, 0)
mata: st_matrix("brow", rowsum(st_matrix("X_true"))); st_matrix("bcol", colsum(st_matrix("X_true"))')
input double(x1 x2 x3 x4 x5)
. . 4.5 . .
0 2.9 . 0 6.2
0 0 9.8 9.9 .
. . 0 . .
end
tmpinvi full, ival(x1-x5) brow(brow) bcol(bcol) lower(0) get(x1 x2 x3 x4 x5) update
list
display "step1: " e(step1) ", final: " e(final_status) ", rho = " %8.1e e(rho) ", fixed: " e(n_fixed)
mata: printf("max |X_hat - X_true| = %8.1e\n", max(abs(st_data(., "x1-x5") - st_matrix("X_true"))))

* AP (TM) 4 x 4 table with known totals and a noisy prior for the first
* row (ival): static, programmatic (preestimation) and fixed-cell bounds
clear
matrix X_true = (7.0, 4.7, 7.3, 6.8 \ 3.1, 5.5, 2.2, 8.4 \ 6.0, 1.9, 4.4, 3.3 \ 2.5, 7.7, 5.1, 1.6)
mata: st_matrix("brow", rowsum(st_matrix("X_true"))); st_matrix("bcol", colsum(st_matrix("X_true"))')
input double(x1 x2 x3 x4)
9.1 3.8 6.4 5.5
. . . .
. . . .
. . . .
end
quiet tmpinvi full, ival(x1-x4) brow(brow) bcol(bcol) lower(0)
display "(a) x >= 0: rho = " %6.4f e(rho) ", fixed = " e(n_fixed)
mata: st_matrix("e(X)")[1, .]
program define band_bounds
    quiet mata: v = vec(st_data(., "x1-x4")')
    quiet mata: st_strscalar("lb", invtokens(strofreal(editmissing(0.99 :* v, 0), "%21.0g")'))
    quiet mata: st_strscalar("ub", invtokens(strofreal(1.01 :* v, "%21.0g")'))
end
quiet tmpinvi full, ival(x1-x4) brow(brow) bcol(bcol) preestimation(band_bounds) ilowerbound(lb) iupperbound(ub)
display "(b) prior +- 1%: rho = " %6.4f e(rho) ", fixed = " e(n_fixed)
mata: st_matrix("e(X)")[1, .]
program define fixed_bounds
    quiet mata: v = vec(st_data(., "x1-x4")')
    quiet mata: st_strscalar("lb", invtokens(strofreal(editmissing(v, 0), "%21.0g")'))
    quiet mata: st_strscalar("ub", invtokens(strofreal(v, "%21.0g")'))
end
quiet tmpinvi full, ival(x1-x4) brow(brow) bcol(bcol) preestimation(fixed_bounds) ilowerbound(lb) iupperbound(ub)
display "(c) prior cells fixed: rho = " %6.4f e(rho) ", fixed = " e(n_fixed)
mata: st_matrix("e(X)")[1, .]

* Three 5 x 5 tables with incomplete prior information (ival), estimated
* in a loop: the hooks report the share of missing cells and the outcome
* of each CLSP fit
clear
set seed 42
program define report_missing
    quiet mata: st_numscalar("share", mean(vec(st_data(., "x1-x5") :>= .)))
    display "missing = " %4.2f share
end
program define report_fit
    display "  step1 = " e(step1) ", final = " e(final_status) ", solver = " e(solver) ", rho = " %6.4f e(rho) ", fixed = " e(n_fixed)
end
forvalues t = 0/2 {
    clear
    quiet set obs 5
    quiet mata: X = 5 * runiform(5, 5) :* (runiform(5, 5) :> 0.3)
    quiet mata: st_matrix("brow", rowsum(X)); st_matrix("bcol", colsum(X)' * (1 + 0.02 * `t'))
    quiet mata: V = X :/ (runiform(5, 5) :< 0.4)                // missing cells: x / 0 = .
    quiet mata: (void) st_addvar("double", "x" :+ strofreal(1..5)); st_store(., "x" :+ strofreal(1..5), V)
    tmpinvi full, ival(x1-x5) brow(brow) bcol(bcol) lower(0) python preestimation(report_missing) postestimation(report_fit)
}

* AP (TM) 3 x 3 symmetric table with an asymmetric cell-specific bound
* and a known cell: replacevalue(), keepestimates and update
clear
matrix brow = (3 \ 5 \ 4)
matrix bcol = (3 \ 5 \ 4)
input double(x1 x2 x3)
. . .
2 . .
. . .
end
quiet tmpinvi full, ival(x1-x3) brow(brow) bcol(bcol) lower(0) upper(. 0.1 . . . . . . .) symmetric keepestimates
matlist e(X), format(%9.4f) nohalf
quiet tmpinvi full, ival(x1-x3) brow(brow) bcol(bcol) lower(0) upper(. 0.1 . . . . . . .) symmetric get(x1 x2 x3) update
matlist e(X), format(%9.4f) nohalf
matlist e(replaced), nohalf
list

* AP (TM) 12 x 12 trade matrix with a zero diagonal and 30% of known
* cells (ival), estimated as reduced models of (7, 7), i.e. 2 x 2 blocks
* of 6 x 6 cells
clear
set seed 123456789
quiet set obs 12
quiet mata: X = abs(rnormal(12, 12, 0, 1)) :* (1 :- I(12)); st_matrix("X_true", X)
quiet mata: st_matrix("brow", rowsum(X)); st_matrix("bcol", colsum(X)')
quiet mata: V = X :/ (runiform(12, 12) :< 0.3)              // missing cells: x / 0 = .
quiet mata: (void) st_addvar("double", "x" :+ strofreal(1..12)); st_store(., "x" :+ strofreal(1..12), V)
program define report_block
    display "block " e(model_i) ": step1 = " e(step1) ", residual = " %8.1e e(residual)
end
tmpinvi 7 7, ival(x1-x12) brow(brow) bcol(bcol) lower(0) exactdiagonal postestimation(report_block) loop
display "sweeps: " e(sweeps) ", converged: " e(converged) ", change = " %8.1e e(check_change) ", residual = " %8.1e e(check_residual)
mata: printf("max |row sums - brow| = %8.1e\n", max(abs(rowsum(st_matrix("e(X)")) - st_matrix("brow"))))
```

## Stored results

`tmpinvi` stores the following in `e()`:

**Scalars**

| Result | Description |
|:---|:---|
| `e(N)` | number of observations in `e(sample)` |
| `e(r)` | number of refinement iterations performed in Step 1 |
| `e(rcond)` | relative cutoff on the singular values (**0** – the default cutoff, **-1** – the tolerance) |
| `e(tolerance)` | tolerance of the estimator |
| `e(alpha)` | weight *α* of the Step 2 objective |
| `e(rank)` | effective rank of **AZ**, i.e. the rank of **A**ₖ |
| `e(rho)` | *ρ* = ‖**b** − **w**\*‖₂, the smallest residual norm of the retained system **A**ₖ under the bounds (missing with **nofinal**) |
| `e(residual)` | residual norm ‖**b** − **Az**‖₂ on the original **A** |
| `e(kappaC)` | condition number of \[**C**, **S**, **0**\] |
| `e(kappaB)` | condition number of **A**\[**C**, **S**, **0**\]⁺ |
| `e(kappaA)` | condition number of **A** |
| `e(rmsa)` | total RMSA of the constraint rows (after `estat corr`) |
| `e(r2_partial)` | R² of the model rows **M** |
| `e(nrmse)` | NRMSE of all rows of **A** |
| `e(nrmse_partial)` | NRMSE of the model rows **M** |
| `e(slack_sign)` | **1** if the slacks of **S** are non-negative, **0** otherwise |
| `e(scale)` | **1** if the columns of **AZ** are equilibrated, **0** otherwise |
| `e(n_fixed)` | number of components of **z** in the final working set of Step 1, i.e. fixed at a bound; it is not the number of binding bounds, since a free component can also end at a bound |
| `e(kkt_error)` | largest KKT violation of Step 1 (without bounds, of **ẑ**₀, unweighted) |
| `e(bound_error)` | largest bound violation of **z** |
| `e(eq_error)` | equality error ‖**A**ₖ**z** − **w**\*‖₂ of Step 2 (missing with **nofinal**) |
| `e(converged)` | reduced model: **1** if the sweeps met their stopping rule within **sweeplimit()**, every block fit of the last sweep converged and no cell was replaced, **0** otherwise (missing in the full model), copied from [`tmpinv`](https://github.com/econcz/stata-tmpinv) or [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2); the totals and the known values are not part of it (see `e(check_residual)`) |
| `e(check_change)` | reduced model: the stopping criterion of the last sweep, in units of its tolerance (≤ 1: settled; missing in the full model) |
| `e(check_residual)` | reduced model: the largest residual of a total or known value of `e(X)`, in units of its tolerance (≤ 1: met; missing if a cell was replaced and in the full model) |

> (the scalars and macros of the CLSP model and all matrices except `e(X)` and `e(replaced)` refer to the full model or to the block `e(model_i)`; `e(sweeps)`, `e(converged)`, `e(check_change)` and `e(check_residual)` to the whole table)

**Macros**

| Result | Description |
|:---|:---|
| `e(cmdline)` | command passed to [`tmpinv`](https://github.com/econcz/stata-tmpinv) or [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2) (with **ival()** as **model()** and **bval()**) |
| `e(cmd)` | `tmpinv` or `tmpinvl2` |
| `e(estat_cmd)` | program used to implement `estat` |
| `e(title)` | title of the estimation |
| `e(model_i)` | position of the block loaded into `e()` (**1** in the full model) |
| `e(model_n)` | number of blocks (**1** in the full model) |
| `e(sweeps)` | number of block sweeps of the reduced model (**.** in the full model) |
| `e(reduced)` | `.ster` file of the blocks (reduced model, [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2)) |
| `e(fit_id)` | identifier of the estimation ([`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2)) |
| `e(final)` | **True** if Step 2 was requested, **False** otherwise |
| `e(step1)` | status of Step 1: **converged**, **bvls fallback** or **not converged:** *reason* |
| `e(rho_source)` | source of **w**\*: **pinv**, **bvls** or **skipped** (with **nofinal**) |
| `e(final_status)` | status of Step 2: **optimal**, **optimal_inaccurate**, **skipped** or **fallback:** *reason* |
| `e(solver)` | solver of Step 2, e.g. **OSQP**, **dual Newton (Mata)** or **none (anchor feasible)** |
| `e(retry)` | reason of a retry with CLARABEL, or **None** ([`tmpinv`](https://github.com/econcz/stata-tmpinv)) |
| `e(polish)` | outcome of the polish of the *α* = 1 solution on its active set: **True**, **False** or **None** ([`tmpinv`](https://github.com/econcz/stata-tmpinv)) |
| `e(seed)` | random seed of `estat ttest` |
| `e(distribution)` | distribution of the simulated **b** in `estat ttest, simulate` |

**Matrices**

| Result | Description |
|:---|:---|
| `e(X)` | *m* × *p* fitted table (every cell from the fit; see [Methods](#methods)) |
| `e(replaced)` | *m* × *p* indicator of the cells of `e(X)` set to **replacevalue()** (**1**) or not (**0**) |
| `e(zhat0)` | unbounded Step 1 estimate **ẑ**₀ = **A**ₖ⁺**b**, the anchor of Step 2 |
| `e(zhat)` | Step 1 estimate **ẑ** |
| `e(z)` | final solution **z**; equals **ẑ** if Step 2 is skipped or falls back |
| `e(x)` | variable component **x** of **z** as a matrix of the full model or of the block |
| `e(y)` | slack component (**y**, **y**ᵣ) of **z** |
| `e(x_lb)` | lower bounds on the cells (missing if unbounded) |
| `e(x_ub)` | upper bounds on the cells (missing if unbounded) |
| `e(z_lower)` | lower sensitivity band of **z**, based on *κ*(**A**) |
| `e(z_upper)` | upper sensitivity band of **z**, based on *κ*(**A**) |
| `e(x_lower)` | lower sensitivity band of **x** |
| `e(x_upper)` | upper sensitivity band of **x** |
| `e(y_lower)` | lower sensitivity band of **y** |
| `e(y_upper)` | upper sensitivity band of **y** |

**Functions**

| Result | Description |
|:---|:---|
| `e(sample)` | marks estimation sample |

For [`tmpinv`](https://github.com/econcz/stata-tmpinv), hidden results, listed by `ereturn list, all`, hold the internal state: `e(iteration_limit)`, `e(r_max)`, `e(tol_v)`, `e(rmsa_failures)` and `e(nrmse_ttest_failures)`; the matrices `e(A)`, `e(rhs)`, `e(Z)`, `e(C_idx)`, `e(sv_discarded)`, `e(rmsa_i)`, `e(rmsa_d*)` and `e(nrmse_ttest)`; the fitted (block) models `e(tmpinv)` and the flag `e(full)`, from which `estat` and the replay reproduce the fit.

In addition, the following is stored in `r()`:

**Macros**

| Result | Description |
|:---|:---|
| `r(inverse)` | type of the generalized inverse (**Moore-Penrose** or **Bott-Duffin**) |
| `r(x_bounds)` | bounds on the cells as displayed in the summary |

**Matrices**

| Result | Description |
|:---|:---|
| `r(rmsa_i)` | summary statistics (min, max, mean, sd) of the RMSAᵢ after deleting each constraint row |
| `r(rmsa_dkappaC)` | summary statistics of the changes of `e(kappaC)` after deleting each constraint row |
| `r(rmsa_dkappaB)` | summary statistics of the changes of `e(kappaB)` after deleting each constraint row |
| `r(rmsa_dkappaA)` | summary statistics of the changes of `e(kappaA)` after deleting each constraint row |
| `r(rmsa_dnrmse)` | summary statistics of the changes of `e(nrmse)` after deleting each constraint row |
| `r(rmsa_dzhat)` | summary statistics of the changes of `e(zhat)` (L2 norm) after deleting each constraint row |
| `r(rmsa_dz)` | summary statistics of the changes of `e(z)` (L2 norm) after deleting each constraint row |
| `r(rmsa_dx)` | summary statistics of the changes of `e(x)` (L2 or Frobenius norm) after deleting each constraint row |
| `r(z_lower)` | summary statistics of the lower sensitivity band of **z** |
| `r(z_upper)` | summary statistics of the upper sensitivity band of **z** |
| `r(x_lower)` | summary statistics of the lower sensitivity band of **x** |
| `r(x_upper)` | summary statistics of the upper sensitivity band of **x** |
| `r(y_lower)` | summary statistics of the lower sensitivity band of **y** |
| `r(y_upper)` | summary statistics of the upper sensitivity band of **y** |

The results in `r()` are updated when the command is replayed and are replaced by any later r-class command, including `estat corr` and `estat ttest`.

## Warnings and troubleshooting

`tmpinvi` displays the warnings of **pytmpinv** and **pyclsp** (Python *RuntimeWarning*s and *UserWarning*s) as notes (`note: ...`) and their input errors as error messages. The estimates are still returned after a note. The outcome is recorded in `e(step1)` and `e(final_status)`, together with the achieved errors `e(kkt_error)`, `e(bound_error)` and `e(eq_error)`.

A fit is usable as intended if `e(step1)` is *converged* or *bvls fallback* and `e(final_status)` does not start with *fallback*.

The notes, their meaning and remedies:

**note: User-provided S is ignored in the reduced model.**

`slackvars()` was specified with a reduced model. *Remedy:* fit the full model to use signed slacks.

**note: Reduced model: the block sweeps did not converge in … sweeps (largest change of a cell … times its tolerance…); increase sweep_limit.**

The last table is returned (`e(converged)` = **0**); it may not reproduce the totals. *Remedy:* increase `sweeplimit()` or use larger blocks.

**note: Reduced model: after … sweeps, a total or known value of the table is unmet by … times its tolerance, although the row and column totals agree (…); compare with the full model.**

Known cells of `ival()` or bounds that conflict with the totals, or sweeps that stopped far from the fit (`e(check_residual)` &gt; 1). *Remedy:* compare with the full model (**full**), whose least-squares fit shows whether the data conflict.

**note: Bounded least-squares active set did not converge (&lt;reason&gt;); using scipy BVLS**

The active-set method of the bounded Step 1 cycled (*cycle*), reached `iterationlimit()` passes (*iteration_limit*) or failed the KKT verification (*KKT error … &gt; tol_g = …*). `scipy.optimize.lsq_linear` solved the same problem, and its solution passed the same verification; `e(step1)` is *bvls fallback*. *Remedy:* usually none, since the result is a verified bounded least-squares solution. If the note occurs often, equilibrate the columns (`scale`) or, for *iteration_limit*, increase `iterationlimit()`.

**note: Bounded least-squares active set did not converge (&lt;reason&gt;; scipy BVLS: &lt;error&gt;); the last feasible estimate is kept**

Both methods failed. `e(zhat)` is the last feasible point of the active-set method: it satisfies the bounds but is not a verified minimizer. `e(step1)` is *not converged: &lt;reason&gt;*, and `e(kkt_error)` reports its KKT violation. Step 2 is still run, but its target **w**\* is then not the bounded least-squares fit. *Remedy:* do not use the estimate as a least-squares solution; equilibrate the columns with `scale` (or rescale the columns and the bounds before the fit) or discard near-null directions with a larger `rcond()`. All cells of the (block) model whose Step 1 failed are set to `replacevalue()` and marked in `e(replaced)`, also if they lie within their bounds, unless `keepestimates` is specified.

**note: the rows of a connected block of A differ in scale by a factor of … (&gt; 1e+12): its small rows are met only to the rounding of its large ones, and their fit may be inaccurate**

The totals and known cells of one table (or block) differ in scale by more than the supported range, e.g. cells or bounds of 10⁻⁹ next to totals of 10⁴; see [Warnings in clspl2](https://github.com/econcz/stata-clspl2). *Remedy:* fix cells that are known to be 0 by bounds (`exactdiagonal`, or **ilowerbound()** = **iupperbound()** = 0) instead of tiny upper bounds, and check the small rows.

**note: Step 2 failed (&lt;reason&gt;); falling back to zhat**

The solution of Step 2 was not accepted: the solver raised an error, returned a status other than *optimal* or *optimal_inaccurate* or failed the verification (*verification failed: …* or, for the check of the returned solution, *final verification failed: …*). With the default solver for *α* = 1 (OSQP), this happens only after a retry with CLARABEL. The Step 1 estimate is returned (`e(z)` = `e(zhat)`), `e(final_status)` is *fallback: &lt;reason&gt;* and `e(residual)` is that of **ẑ**.

*Remedy:* the Step 1 estimate remains a (bounded) least-squares solution, and only the selection by *α* is lost. Try `scale`, another solver (`solver(clarabel)`, `solver(ecos)` or `solver(scs)`) or solver options in `cvxopt()`. Without active bounds or signed slacks and with a diagonal **Z**, Step 2 does not change **ẑ**, and `nofinal` skips it.

With `l2` or `alpha(1)`, the notes of Step 1 and Step 2 are those of [tmpinvl2](https://github.com/econcz/stata-tmpinvl2).

The notes of `estat corr` and `estat ttest` are those of [clsp](https://github.com/econcz/stata-clsp). Invalid inputs (e.g. totals of the wrong length, `model()` without `bval()`, malformed bounds, an invalid specification of the reduced model or `symmetric` for a non-square table) stop with an error message that names the problem.

## Limitations

- **Soft totals and known values.** The totals, the known values (including the known cells of `ival()`) and the rows of `zerodiagonal` are least-squares rows: in an inconsistent system, they are traded off against each other and are in general not met exactly, although an individual row may still be met exactly. Exact restrictions are available only as bounds (non-negativity, upper limits, fixed cells by equal bounds, `exactdiagonal`); signed slacks (`slackvars()`) make a total an inequality only on its feasible side.
- **Reduced model.** If every block keeps the nonzero singular directions needed for its least-squares update (as with the default cutoff), the sweeps converge toward a least-squares fit of the full problem, but not necessarily toward the minimum-norm (Step 2) solution of the full model, so that the estimate differs from the full-model estimate when the least-squares solution is not unique.

  A cutoff `rcond()` applies to the singular values of each block separately, so that the sweeps then fit another objective than the full model with the same cutoff, and the result depends on the partition `reduced()`. The tolerances of the sweeps scale with the cells, the totals and the known values, so that the units of the table hardly change the number of sweeps of a reduced model. The convergence is linear and can be slow (one CLSP fit per block and sweep): the stopping rule allows for a slow contraction, reaching `sweeplimit()` issues a note and a total or known cell left unmet although the totals agree issues another (`e(check_residual)`).

  The model rows must select cells; signed slacks and grouped totals (*i*, *j* &gt; 1) are not supported; the stored diagnostics refer to the block fits of the last sweep only (`e(model_i)`, `e(model_n)`).
- **Symmetrization after the fit.** `symmetric` averages the estimate with its transpose after the fit: asymmetric bounds can then be violated (the cells concerned are set to `replacevalue()`), and known cells are preserved only if their mirror cells are known with the same values.
- **Step 2 needs active bounds.** Without bounds (and signed slacks), Step 2 returns the Step 1 estimate for every *α*.
- **Heuristic diagnostics.** The t-tests, the sensitivity bands and the correlogram are heuristic diagnostics without statistical coverage (see [Limitations](https://github.com/econcz/stata-clsp) in [`clsp`](https://github.com/econcz/stata-clsp)).
- **Fitted table versus completed data.** `e(X)` and `get()` without `update` give the fitted table, not the observed cells; `get(`*ival vars*`) update` gives the completed data. A simulation that recovers the true table does not show that the data identify it.
- **Replay and estat after a fit.** Replay and `estat` call [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2) or [`tmpinv`](https://github.com/econcz/stata-tmpinv) by the same rule as the estimation, not by `e(cmd)`: after a fit by [`tmpinv`](https://github.com/econcz/stata-tmpinv), the replay of a reduced model needs `python`; after a fit by [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2), `estat` needs `l2`.
- **Programs are run as written.** `preestimation()` and `postestimation()` run arbitrary user-written Stata programs, which may change the data in memory; `ilowerbound()` and `iupperbound()` name scalars that such programs can set.
- **Dense matrices.** All matrices are dense, and the number of unknowns is *mp*: the canonical matrix of a full model has (*m* + *p* + *l*) × *mp* entries, and its singular value decomposition and the (*mp*) × (*mp*) projector **Z** are computed and stored. The Python implementation needs about 0.3 s and 20 MB for a 40 × 40 table and 4 s and 328 MB for an 80 × 80 table (`lowerbound(0)`); larger tables require the reduced model or another method.

## What's new in version 2.1.0

Version 2.1.0 works with [`tmpinv`](https://github.com/econcz/stata-tmpinv) and [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2) 2.1.0 (**pytmpinv** 5.1.0, and through it **pyclsp** 5.1.0):

- reduced model: the new stored results `e(converged)`, `e(check_change)` and `e(check_residual)` of both commands (whether the sweeps settled, and the stopping criterion of the last sweep and the largest residual of a total or known value, each in units of its tolerance) are available to the postestimation and kept after **get()** and `by`;
- through both commands, the bounds of `ilowerbound()` and `iupperbound()` keep the numbers as typed, at full double precision; they were rounded to 13 significant digits;
- through both commands, the sweeps of the reduced model stop when the change of every cell is within **tolerance()** of its own scale (plus a rounding floor; times *q*/(1 − *q*) while they contract slowly by a factor *q*), instead of **tolerance()**·max|**X**|, which stopped small cells next to large ones far from the fit without a note (a 4 × 4 table diag(10⁸, 1, 1, 1) with its diagonal known, **x** ≥ 0 and blocks **3 3** at 0.40 instead of 1 on the diagonal); a total or known cell left unmet while the row and column totals agree issues a note.

## What's new in version 2.0.0

Version 2.0.0 works with [`tmpinv`](https://github.com/econcz/stata-tmpinv) and [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2) 2.0.0 (the CLSP 5.0 methodology):

- the new options of both commands (**exactdiagonal**, **keepestimates**, **noslacksign**, **scale**, **sweeplimit()** and, for [`tmpinv`](https://github.com/econcz/stata-tmpinv), **solver()**) are passed through, and `e(replaced)` and `e(sweeps)` are available to the postestimation;
- **alpha()** takes a single value; with **l2** or **alpha(1)**, **alpha()** is not passed to [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2), and **l2** with another **alpha()** produces an error;
- **loop** replays each block with the command that estimated the model ([`tmpinv`](https://github.com/econcz/stata-tmpinv) or [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2)); it always used [`tmpinv`](https://github.com/econcz/stata-tmpinv);
- **get()** with a single name created a wrong variable name; it now creates *name*1, *name*2, ... for the columns of `e(X)`;
- with **python**, **if** and **in** were not applied to the data passed to **pytmpinv** by [`tmpinv`](https://github.com/econcz/stata-tmpinv) (the whole dataset was used); this is fixed, and an unknown option produces an error of [`tmpinv`](https://github.com/econcz/stata-tmpinv) or [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2) instead of being ignored;
- **ival()** read the prior values from all observations; it now uses the rows of the estimation sample (**if**, **in** and the rows with missing totals, also when **brow()**, **bcol()** or **slackvars()** is given as a wildcard or a range), as [`tmpinv`](https://github.com/econcz/stata-tmpinv) and [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2) do;
- one missing **ival()** cell caused all the known cells to be ignored; a missing cell is now an unknown cell, and the other cells are kept (also with **missingokay**);
- `e(sample)` was empty after `by` or **get()**; it now marks the observations of the last estimation;
- **get()** with **replace** left the variables unchanged, and **get()** of new variables under `by` stopped at the second group; both are fixed, and the variables created by **preestimation()** no longer pass to the next group;
- with **l2**, a reduced model without known cells failed, `e(sample)` of a reduced model was empty and a later reduced fit replaced the blocks of a stored one (see [`tmpinvl2`](https://github.com/econcz/stata-tmpinvl2)).

## Author

**Ilya Bolotov**<br>Prague University of Economics and Business<br>Prague, Czech Republic<br>[ilya.bolotov@vse.cz](mailto:ilya.bolotov@vse.cz)

Thanks for citing this software and my works on the topic:

> Bolotov, I. (2026). TMPINVI: Stata module solving Interactive Tabular Matrix Problems via Pseudoinverse Estimation (TMPinvI) program is a wrapper for the TMPinv-estimator commands tmpinv and tmpinvl2 with options extending its functionality to pre/postestimation. Available from <https://ideas.repec.org/c/boc/bocode/s459294.html>.

> Bolotov, I. (2025). CLSP: Linear Algebra Foundations of a Modular Two-Step Convex Optimization-Based Estimator for Ill-Posed Problems. Mathematics, 13(21), 3476. Available from <https://doi.org/10.3390/math13213476>.

## License

GNU General Public License, version 3 (GPL-3.0-only). See [LICENSE](LICENSE).
