{smcl}
{* *! version 2.1.0  05dec2026}{...}
{viewerjumpto "Syntax" "tmpinvi##syntax"}{...}
{viewerjumpto "Description" "tmpinvi##description"}{...}
{viewerjumpto "Methods" "tmpinvi##methods"}{...}
{viewerjumpto "Postestimation" "tmpinvi##postestimation"}{...}
{viewerjumpto "Remarks" "tmpinvi##remarks"}{...}
{viewerjumpto "Examples" "tmpinvi##examples"}{...}
{viewerjumpto "Stored results" "tmpinvi##results"}{...}
{viewerjumpto "Warnings and troubleshooting" "tmpinvi##warnings"}{...}
{viewerjumpto "Limitations" "tmpinvi##limitations"}{...}
{viewerjumpto "What's new" "tmpinvi##whatsnew"}{...}

{title:Title}
{phang}
{cmd:tmpinvi} {hline 2} Interactive Tabular Matrix Problems via Pseudoinverse
Estimation (TMPinvi), a wrapper for the TMPinv commands {helpb tmpinv} and
{helpb tmpinvl2} with options for prior cell information, pre- and
postestimation

{title:Requirements}

{phang}
{helpb tmpinv} (version {bf:2.1.0} or later): Tabular Matrix Problems via
Pseudoinverse Estimation (TMPinv), a two-step estimator for underdetermined,
ill-posed or structurally constrained allocation problems using least
squares and convex optimization, with the Python module {bf:pytmpinv}
(version {bf:5.1.0} or later, with {bf:pyclsp} 5.1.0 or later).

{phang}
{helpb tmpinvl2} (version {bf:2.1.0} or later): the same estimator for the
special case {it:α} = 1 (the L2 norm) in Mata.

{marker syntax}{...}
{title:Syntax}

{p 8 17 2}
{cmdab:tmpinvi}
{help strings:{it:string}}
{ifin}
[{cmd:,} {it:options}]

{synoptset 35 tabbed}{...}
{synopthdr}
{synoptline}

{syntab:Problem definition}
{synopt :{it:string}}Model: {bf:full} (any string without digits)
        {hline 1} the full model; {bf:# #} {hline 1} a reduced model with
        blocks of ({it:r} − 1) × ({it:c} − 1) cells, where {it:r}, {it:c}
        ≥ 3 are the given dimensions (edge blocks may be smaller), estimated
        by block-coordinate (Gauss-Seidel) sweeps. For example, {bf:6 6}
        gives blocks of 5 × 5 cells.{p_end}
{synopt :{opth red:uced(#)}}Position of the block of a reduced model whose
        results are loaded into {cmd:e()}, from {bf:-}{it:n} (the first of
        {it:n} blocks) to {it:n} (the last); a negative position counts from
        the last block (default {bf:-1}). Also allowed on replay, which
        calls {helpb tmpinvl2} unless {bf:python} is specified: after a fit
        by {helpb tmpinv}, replay with {bf:python}.{p_end}

{syntab:Solver}
{synopt :{opt py:thon}}Call the Python-based {helpb tmpinv} regardless of
        {bf:alpha()}. By default, {helpb tmpinv} is called, unless
        {bf:alpha(1)} is specified, in which case {helpb tmpinvl2} is called;
        {bf:python} overrides this rule.{p_end}
{synopt :{opt l2:}}Call the Mata-based {helpb tmpinvl2}, which solves Step 2
        at {it:α} = 1 (the default {it:α} of {helpb tmpinv}); an
        {bf:alpha()} other than {bf:1} is an error.{p_end}

{syntab:Right-hand side}
{synopt :{opth brow:(strings:string)}}Row totals of {bf:X}, a
        {help varname:{it:varname}} or the name of an existing matrix.
        Required.{p_end}
{synopt :{opth bcol:(strings:string)}}Column totals of {bf:X}, a
        {help varname:{it:varname}} or the name of an existing matrix.
        Required.{p_end}
{synopt :{opth bval:(strings:string)}}Known cell values, the right-hand side
        of the rows of {bf:model()}, a {help varname:{it:varname}} or the
        name of an existing matrix. Overridden by {bf:ival()}.{p_end}

{syntab:Left-hand side}
{synopt :{opth s:lackvars(strings:string)}}Block {bf:S} of the slack
        coefficients of the totals, a {help varlist:{it:varlist}} or the
        name of an existing matrix, with one row per row and column total
        (row totals first) and entries in {{bf:0}, {bf:±1}}, a zero-padded
        subset of ±{bf:I}: {bf:+1} encodes a "≤" total and {bf:−1} a "≥"
        total; a total without a slack is an equality (least-squares) row.
        By default, the slacks are non-negative (see {bf:noslacksign}), so
        that a total is free on its feasible side and a least-squares row on
        its infeasible side. Ignored in the reduced model, with a
        note.{p_end}
{synopt :{opth mod:el(strings:string)}}Block {bf:M} of the model rows, a
        {help varlist:{it:varlist}} or the name of an existing matrix, with
        {it:mp} columns (the cells of {bf:X}, row by row) and the right-hand
        side {bf:bval()}; it encodes known cell values. In the reduced model,
        {bf:M} must consist of rows of the identity matrix, i.e. each row
        selects one cell. Overridden by {bf:ival()}.{p_end}
{synopt :{opth i:(#)}}Number of consecutive rows of {bf:X} summed by one row
        total (default {bf:1}); not supported in the reduced model.{p_end}
{synopt :{opth j:(#)}}Number of consecutive columns of {bf:X} summed by one
        column total (default {bf:1}); not supported in the reduced
        model.{p_end}
{synopt :{opt zerod:iagonal}}Add the soft model rows {it:x}ₖₖ = 0 for the
        diagonal of {bf:X} (least-squares rows). Mutually exclusive with
        {bf:exactdiagonal}.{p_end}
{synopt :{opt exact:diagonal}}Enforce exact zeros on the diagonal of {bf:X}
        by the bounds (0, 0) on the diagonal cells; the bounds must admit 0
        there. Mutually exclusive with {bf:zerodiagonal}.{p_end}
{synopt :{opt sym:metric}}Average the estimate with its transpose,
        {cmd:e(X)} = ({cmd:e(X)} + {cmd:e(X)}')/2, after the fit (after the
        sweeps in the reduced model). It applies to {cmd:e(X)} only; for a
        symmetric model, add symmetry rows to {bf:M} in a full
        model.{p_end}

{syntab:Prior information}
{synopt :{opth ival:(varlist)}}Known cell values from the dataset, one
        variable per column of {bf:X} and one observation per row, read on
        the estimation sample (also under {cmd:by:}). The nonmissing values
        become {bf:model()} and {bf:bval()}; a missing value is an unknown
        cell (also with {bf:missingokay}) and does not exclude its
        observation. Overrides {bf:bval()} and {bf:model()}; ignored if all
        values are missing.{p_end}
{synopt :{opth ilower:bound(name)}}Lower bounds on the cells from the string
        scalar {it:name}, e.g. set by {bf:preestimation()} (also under
        {cmd:by:}; see {ul:{bf:Examples}}). Overrides
        {bf:lowerbound()}.{p_end}
{synopt :{opth iupper:bound(name)}}Upper bounds on the cells from the string
        scalar {it:name}, as {bf:ilowerbound()}. Overrides
        {bf:upperbound()}.{p_end}
{synopt :{opth lower:bound(numlist)}}Lower bounds on the cells: a single
        value for all {it:mp} cells or one value per cell, row by row. A
        missing value ({bf:.} or {bf:.a}{hline 1}{bf:.z}) denotes an
        unbounded side ({bf:−∞}). The bounds are enforced exactly (block by
        block in the reduced model). Overridden by
        {bf:ilowerbound()}.{p_end}
{synopt :{opth upper:bound(numlist)}}Upper bounds on the cells, specified as
        in {bf:lowerbound()} (a missing value denotes {bf:+∞}). Overridden
        by {bf:iupperbound()}.{p_end}
{synopt :{opth replace:value(numlist)}}Replacement value (a number or a
        missing value) for the cells of a full or block model whose bounded
        Step 1 did not converge and for the cells that violate their bounds
        by more than {bf:tolerance()}, also after {bf:symmetric}, together
        with their mirror cells (default {bf:.}). The replaced cells are
        marked in {cmd:e(replaced)}; in the reduced model, a replaced cell
        sets {cmd:e(converged)} to {bf:0} and {cmd:e(check_residual)} to
        missing. Mutually exclusive with {bf:keepestimates}.{p_end}
{synopt :{opt keep:estimates}}Do not replace any cell; {cmd:e(replaced)}
        is a zero matrix.{p_end}
{synopt :{opt noslacks:ign}}Do not require the slacks of {bf:S} to be
        non-negative (by default, they are if {bf:S} is supplied). Ignored in
        the reduced model.{p_end}
{synopt :{opt scale}}Equilibrate the columns of {bf:A}{bf:Z} to unit L2
        norms and solve both steps in the scaled variables.{p_end}
{synopt :{opth sweep:limit(#)}}Maximum number of block sweeps in the reduced
        model (default {bf:100}). The sweeps stop when the change of every
        cell between two sweeps is at most {bf:tolerance()} times its own
        scale (the larger of |{it:x}ᵢⱼ| and the terms of its smallest row,
        column or known value) plus a rounding floor, times
        {it:q}/(1 − {it:q}) while they contract slowly by a factor {it:q}
        (see {help tmpinv##methods:Methods} in {helpb tmpinv}); otherwise, a
        note is displayed and the last table is returned
        ({cmd:e(converged)} = {bf:0}).{p_end}

{syntab:Estimation (first step)}
{synopt :{opth r:(#)}}Number of iterations of the residual-sign refinement
        of Step 1 (default {bf:1}). In the reduced model with more than one
        block, only {bf:r(1)} is supported.{p_end}
{synopt :{opth z:(name)}}Symmetric idempotent matrix (projector) {bf:Z} on
        the space of {bf:z} for the Bott-Duffin inverse. By default,
        {bf:Z} = {bf:I}, i.e. the Moore-Penrose inverse.{p_end}
{synopt :{opth rcond:(real)}}Relative cutoff on the singular values of
        {bf:A}{bf:Z} (of each block in the reduced model): {bf:0} {hline 1}
        the default √(max(rows, columns)·{it:ε}); {bf:-1} {hline 1} the value
        of {bf:tolerance()}; a number in (0, 1) {hline 1} the cutoff itself
        (default {bf:0}).{p_end}
{synopt :{opth tol:erance(real)}}Tolerance of the refinement, of the KKT
        check of Step 1, of the verification of Step 2, of the bound check of
        {bf:replacevalue()} and of the stopping rule and the check of the
        sweeps of the reduced model: {bf:-1} {hline 1} the square root of the
        machine epsilon; a number in (0, 1) {hline 1} the tolerance itself
        (default {bf:-1}).{p_end}
{synopt :{opth iter:ationlimit(#)}}Maximum number of refinement iterations
        and of active-set passes in Step 1; {bf:0} {hline 1} {bf:50}
        (default {bf:0}).{p_end}

{syntab:Estimation (second step)}
{synopt :{opt nofinal}}Skip Step 2, the convex correction, and return
        {bf:z} = {bf:ẑ}.{p_end}
{synopt :{opth alpha:(real)}}Weight {it:α} ∈ [0, 1] of the Step 2
        objective: {bf:0} {hline 1} Lasso (L1); {bf:1} {hline 1} Ridge (L2);
        in between {hline 1} Elastic Net (default {bf:1}). For
        {helpb tmpinv}; {bf:alpha(1)} selects {helpb tmpinvl2} unless
        {bf:python} is specified.{p_end}
{synopt :{opth solv:er(string)}}Name of the CVXPY solver of Step 2, e.g.
        {bf:clarabel}, {bf:osqp} or {bf:scs}. By default, OSQP is used for
        {it:α} = 1 and CLARABEL otherwise, and a failed OSQP solve is
        retried with CLARABEL; a named solver is not retried. For
        {helpb tmpinv}.{p_end}
{synopt :{opth cvx:opt(string asis)}}Python keyword arguments for the
        CVXPY solver, e.g. {cmd:cvxopt(max_iter=1000)}. For
        {helpb tmpinv}.{p_end}

{syntab:Other}
{synopt :{opt miss:ingokay}}Keep the observations with missing values in
        the variables of {bf:brow()}, {bf:bcol()}, {bf:bval()},
        {bf:slackvars()} and {bf:model()} and pass these values as
        {cmd:numpy.nan}. {bf:pytmpinv} and {bf:pyclsp} require finite totals,
        known values and blocks and stop with an error if a value is
        missing. For {helpb tmpinv}.{p_end}
{synopt :{opth condtol:erance(real)}}Relative singular-value cutoff of the
        condition numbers (default {bf:1e-14}; a missing value also gives
        {bf:1e-14}). It is independent of {bf:rcond()}.{p_end}
{synopt :{opth sa:ving(strings:string)}}Path of the {cmd:.ster} file of the
        blocks of a reduced model; by default, each estimation saves its own
        file in {cmd:c(tmpdir)}. For {helpb tmpinvl2}.{p_end}

{syntab:Utilities}
{synopt:{opth pre:estimation(strings:string asis)}}A command, or a program
        defined with {cmd:program define} (possibly of several commands), run
        before the estimation.{p_end}
{synopt:{opth post:estimation(strings:string asis)}}A command or program run
        after the estimation.{p_end}
{synopt:{opt loop:}}Run {bf:postestimation()} for each block of a reduced
        model, with the block loaded into {cmd:e()}. Requires a reduced
        model.{p_end}
{synopt:{opth g:et(varlist:{it:varlist})}}Create, update or replace
        variables from the columns of the fitted table {cmd:e(X)}. A single
        name is expanded to the number of columns of {cmd:e(X)}; otherwise,
        the {help varlist:{it:varlist}} must have exactly that length. Only
        the observations in {cmd:e(sample)} are filled. Under {cmd:by:}, new
        variables are created by the first group and filled by the next
        ones. With {bf:get()} or {cmd:by:}, the data are restored after the
        estimation: the variables created by {bf:preestimation()} are not
        kept.{p_end}
{synopt:{opt double:}}Create the variables as {cmd:double}s. Requires
        {bf:get()}.{p_end}
{synopt:{opt up:date}}Update existing variables: fill only their missing
        values in {cmd:e(sample)}. Requires {bf:get()}.{p_end}
{synopt:{opt replace:}}Replace existing variables: overwrite their values
        in {cmd:e(sample)}. Requires {bf:get()}.{p_end}
{synopt:{opt force:}}Allow nonconformable matrices. Requires
        {bf:get()}.{p_end}
{synopt :{opth for:mat(%fmt)}}Numeric {help format:{it:format}} of new
        variables. Requires {bf:get()}.{p_end}

{synoptline}
{p2colreset}{...}
{p 4 6 2}
{help varname} and {help varlist} in {bf:brow({help strings:{it:string}})},
{bf:bcol({help strings:{it:string}})}, {bf:bval({help strings:{it:string}})},
{bf:slackvars({help strings:{it:string}})},
{bf:model({help strings:{it:string}})} and
{bf:get({help varlist:{it:varlist}})} may not contain time-series operators
or factor variables. They are filtered by {ifin}, and observations with
missing values are excluded unless {bf:missingokay} is specified; see
{help tsvarlist} and {help fvvarlist}.{p_end}
{p 4 6 2}
{opt by}, {opt collect}, {opt fp}, {opt rolling}, {opt statsby} and {cmd:xi}
are allowed; see {help prefix}.{p_end}
{marker weight}{...}
{p 4 6 2}
{cmd:weight}s are not allowed; see {help weight}.
{p_end}
{p 4 6 2}
See {ul:{bf:Postestimation}} for features available after estimation.{p_end}

{marker description}{...}
{title:Description}

{pstd}
{cmd:tmpinvi} is a wrapper for {helpb tmpinv} (Python) and {helpb tmpinvl2}
(Mata), which implement Tabular Matrix Problems via Pseudoinverse Estimation
(TMPinv), an application of the Convex Least Squares Programming (CLSP)
estimator (Bolotov 2025) to allocation problems (AP), or tabular matrix
problems (TM) for flow variables. A matrix {bf:X} ∈ ℝᵐˣᵖ is estimated from
its known row and column totals, known cells and bounds on the cells. The
estimation follows the CLSP 5.1 methodology.

{pstd}
{cmd:tmpinvi} takes the prior (known) cells from variables of the dataset
({cmd:ival()}) and the bounds from string scalars ({cmd:ilowerbound()},
{cmd:iupperbound()}), runs user-written programs before and after the
estimation ({cmd:preestimation()}, {cmd:postestimation()}) and can write the
fitted table back into the dataset ({cmd:get()}, {cmd:update}).

{marker methods}{...}
{title:Methods}

{pstd}
{bf:The estimator.} The table is estimated by {helpb tmpinv} or
{helpb tmpinvl2}: the cells {bf:x} = vec({bf:X}ᵀ) solve an AP (TM) problem
of CLSP, whose constraint rows are the row and column totals and whose model
rows select the known cells. CLSP solves it in two steps:

{p 8 11 2}
1. {bf:Step 1} finds the best least-squares fit of the totals and known
cells, with the bounds on the cells enforced exactly by bounded-variable
least squares (BVLS), on the retained system {bf:A}ₖ, i.e. {bf:A}{bf:Z}
with the singular values below the cutoff {cmd:rcond()} set to zero.{p_end}
{p 8 11 2}
2. {bf:Step 2} (unless {cmd:nofinal}) keeps this fit and selects, among all
tables that attain it, the one closest to the unbounded pseudoinverse
estimate {bf:ẑ}₀ ({cmd:e(zhat0)}) in a Lasso, Ridge or Elastic Net sense
({it:α}), subject to the bounds.{p_end}

{pstd}
With {cmd:l2} or {cmd:alpha(1)} (without {cmd:python}), {cmd:tmpinvi} calls
{helpb tmpinvl2}, which solves the second step in Mata (closed form without
active bounds, otherwise a dual semismooth Newton method); otherwise, it
calls {helpb tmpinv}.

{pstd}
The properties that matter most in practice:

{phang2}{c -} {bf:Soft totals and known cells, exact bounds.} The totals,
the known cells of {cmd:ival()} and the rows of {cmd:zerodiagonal} are
least-squares rows: in an inconsistent system, they are traded off against
each other, although an individual row may still be met exactly. Only the
bounds on the cells and the signs of the slacks are exact; a
hard-constraint mode is not implemented.{p_end}
{phang2}{c -} {bf:ρ and residual.} {it:ρ} ({cmd:e(rho)}) is the smallest
residual of the retained system {bf:A}ₖ under the bounds; {it:ρ} = 0 means
feasibility within this numerical rank, not that the totals hold exactly.
{cmd:e(residual)} is the residual on the original rows; it equals {it:ρ} up
to solver accuracy unless singular values were discarded.{p_end}
{phang2}{c -} {bf:Defaults and working set.} {cmd:rcond(0)} is the cutoff
√(max(rows, columns)·{it:ε}); the condition numbers use
{cmd:condtolerance()}, not {cmd:rcond()}. {cmd:e(n_fixed)} counts the
final working set of Step 1, not the cells at a bound.{p_end}
{phang2}{c -} {bf:Reduced model.} With a reduced model, the table is
estimated by block-coordinate sweeps, one block at a time with the others
fixed, until the change of every cell is within the tolerance of its own
scale (see {help tmpinv##methods:Methods} in {helpb tmpinv}); the totals and
known values are then checked ({cmd:e(check_residual)},
{cmd:e(converged)}). {cmd:rcond()} is applied to each block separately, so
that the result depends on the partition; the sweeps converge toward a
full-problem fit if every block keeps the nonzero singular directions needed
for its least-squares update.{p_end}

{pstd}
The details are in {help tmpinv##methods:Methods} in {helpb tmpinv} and
{help clsp##methods:Methods} in {helpb clsp}.

{pstd}
{bf:Prior cells.} {cmd:ival()} reads the known cells on the estimation
sample: observation {it:k} of the sample is row {it:k} of {bf:X}, and the
variables are its columns. The nonmissing cells become the model rows
({cmd:model()}) and their values the right-hand side ({cmd:bval()}); a
missing cell is unknown.

{pstd}
{bf:Fitted table and completed data.} {cmd:e(X)} is the fitted table: every
cell comes from the fit, also the known cells of {cmd:ival()}, which are
least-squares rows and need not be reproduced exactly. {cmd:get()} with
new variables or with {cmd:replace} writes this fitted table.
{cmd:get(}{it:ival vars}{cmd:)} with {cmd:update} keeps the observed cells
and fills only the missing ones: the result is the completed data, which
differs from {cmd:e(X)} wherever a known cell is not fitted exactly.

{pstd}
A simulation that recovers the true table from its totals and known cells
does not show that the data identify the table: in an underdetermined
problem, the estimate is the minimum-norm (or {it:α}-selected) solution
among many that fit equally well.

{pstd}
{bf:Sequence.} {cmd:tmpinvi} 1) keeps the current {cmd:by:} group and runs
{cmd:preestimation()}; 2) builds {cmd:model()}, {cmd:bval()} and the bounds
from {cmd:ival()}, {cmd:ilowerbound()} and {cmd:iupperbound()}; 3) calls
{helpb tmpinv} or {helpb tmpinvl2}; 4) runs {cmd:postestimation()} (for
every block with {cmd:loop}); 5) writes {cmd:get()} and restores the data.

{marker postestimation}{...}
{title:Postestimation}

{pstd}
{cmd:tmpinvi estat} passes the subcommand to {helpb tmpinv}, or with
{cmd:l2} or {cmd:alpha(1)} (without {cmd:python}) to {helpb tmpinvl2}.
After a fit by {helpb tmpinvl2}, specify {cmd:l2}; otherwise,
{helpb tmpinv} stops with "results of tmpinv not found". The choice of
{it:α} by cross-validation, {cmd:estat cvalpha}, is described in
{helpb tmpinv}.

{pstd}
Row-deletion correlogram: the total RMSA of the constraint rows and the
effect of deleting each of them:
{break}
{cmdab:. tmpinvi estat corr}
[{cmd:,} {it:options}]

{synoptset 35 tabbed}{...}
{synopthdr}
{synoptline}

{synopt :{opth red:uced(#)}}Position of the block of a reduced model to
        use, loaded into {cmd:e()}; a negative position counts from the last
        block (default {bf:-1}, the last block, also after a replay with
        another {bf:reduced()}).{p_end}
{synopt :{opt reset:}}Recompute the diagnostics instead of replaying the
        stored results.{p_end}
{synopt :{opth thresh:old(real)}}If positive, limit the output to the
        constraint rows with {bf:e(rmsa_i)} ≥
        {bf:threshold({help real:{it:real}})}.{p_end}
{synopt :{opt bar}}Display a vertical bar chart of {bf:e(rmsa_i)} or of the
        stored result named in {bf:matrix({help strings:{it:string}})}. For
        a matrix, a panel of bar charts is produced, with the number of
        columns set by {bf:ncols({help #:{it:#}})}. Mutually exclusive with
        {bf:hbar}.{p_end}
{synopt :{opt hbar}}Display a horizontal bar chart, as {bf:bar}. Mutually
        exclusive with {bf:bar}.{p_end}
{synopt :{opth mat:rix(string)}}Stored result in e() to graph (default
        {bf:rmsa_i}). Requires {bf:bar} or {bf:hbar}.{p_end}
{synopt :{opth ncol:s(#)}}Number of columns of the graph panel for a
        matrix (default {bf:1}). Requires {bf:bar} or {bf:hbar}.{p_end}

{synoptline}
{p2colreset}{...}

{pstd}
Bootstrap or Monte Carlo t-test for the mean of the NRMSE:
{break}
{cmdab:. tmpinvi estat ttest}
[{cmd:,} {it:options}]

{synoptset 35 tabbed}{...}
{synopthdr}
{synoptline}

{synopt :{opth red:uced(#)}}Position of the block of a reduced model to
        use, loaded into {cmd:e()}; a negative position counts from the last
        block (default {bf:-1}, the last block, also after a replay with
        another {bf:reduced()}).{p_end}
{synopt :{opt reset:}}Draw a new sample instead of replaying the stored
        results.{p_end}
{synopt :{opth sample:size(#)}}Size of the sample of NRMSE values under
        H₀ (default {bf:50}).{p_end}
{synopt :{opth seed:(#)}}Random seed (default {cmd:e(seed)}, initially
        {bf:123456789}).{p_end}
{synopt :{opth dist:ribution(string)}}Distribution of the simulated
        {bf:b}: {bf:normal} (standard), {bf:uniform} (on [−1, 1)) or
        {bf:laplace} (scale 1) (default {bf:normal}). Used with
        {bf:simulate}.{p_end}
{synopt :{opt part:ial}}Test the partial NRMSE: in the simulation, the
        entries of {bf:b}_C are kept and those of {bf:b}_M are
        simulated.{p_end}
{synopt :{opt sim:ulate}}Monte Carlo test: refit the model with simulated
        right-hand sides {bf:b}. Otherwise, the fitted residuals are
        resampled (bootstrap) without re-estimation.{p_end}
{synopt:{opth l:evel(#)}}Confidence level (default {bf:95}).{p_end}

{synoptline}
{p2colreset}{...}

{pstd}
The results of the test are those of {helpb ttesti} and are stored in
{cmd:r()}.

{marker remarks}{...}
{title:Remarks}

{pstd}
{helpb tmpinv} requires a Python 3 installation (Python 3.11 or later, with
{bf:pytmpinv} 5.1.0 or later) set with {cmd:python set exec}; see
{helpb python}. {helpb tmpinvl2} requires {helpb clspl2}, which can be
installed from SSC with {cmd:ssc install}.

{pstd}
For reproducibility across platforms, all CLSP implementations compute the
condition numbers from the singular values above the relative cutoff
{cmd:condtolerance()}·{it:σ}ₘₐₓ.

{pstd}
The same estimator is available in Python
({browse "https://pypi.org/project/pytmpinvi/":pytmpinvi}), R
({browse "https://cran.r-project.org/package=rtmpinvi":rtmpinvi}), Julia
({browse "https://github.com/econcz/TMPinvi.jl":TMPinvi.jl}, a port of
rtmpinvi) and MATLAB ({browse "https://github.com/econcz/mtmpinvi":mtmpinvi},
which needs the Optimization Toolbox only for {it:α} < 1). The MATLAB package
is also on
{browse "https://www.mathworks.com/matlabcentral/fileexchange/185407-mtmpinvi":MATLAB Central File Exchange}
and, as {cmd:matlab-mtmpinvi}, in the conda channel {cmd:ilyabolotov}. Like
this command, the Julia and MATLAB ports follow the CLSP 5.1 methodology; their
READMEs contain similar examples with their output (examples with random data
differ by the random-number generator).

{marker examples}{...}
{title:Examples}

        * AP (TM) trade matrix with missing values and a zero diagonal (10
        * years × 5 countries), simulated, where EX and IM are export and import
        * totals, and confidence intervals are obtained from a
        * varying-coefficients model
        {cmd:. clear all}
        {cmd:. local seed = 123456789}
        {cmd:. set   seed  `seed'}

        * sample (dataset)
        {cmd:. local iso2    "CN DE JP NL US "}
        {cmd:. local T    =  10}
        {cmd:. local t0   =  2016}
        {cmd:. local m    :  word count `iso2'}
        {cmd:. local p    = `m'}
        {cmd:. local mn   = `m'*`p'}
        {cmd:. set obs `=`T' * `: word count `iso2'''}
        {cmd:. quiet mata: st_addvar("int",  "year")}
        {cmd:. quiet mata: st_addvar("str3", "iso2")}
        {cmd:. quiet mata: st_addvar("float",(("EX_":+tokens("`iso2'")), }{...}
{cmd:"EX","IM"))}
        {cmd:. quiet mata:  st_store(., "year", }{...}
{cmd:sort(J(`m',1,(`t0'::`t0'+`T'-1)),1))}
        {cmd:. quiet mata: st_sstore(., "iso2", tokens(`T'*"`iso2'")')}
        {cmd:. forvalues t = `t0'/`=`t0'+(`T'-1)' {c -(}}
        {cmd:.     local X   "X`t'"}
        {cmd:.     quiet mata: `X'  =    runiform(`m',`p', 0, 1000  * }{...}
{cmd:1.05^(`t'-`t0'))}
        {cmd:.     quiet mata:  for (i=1; i<=`m'; i++) `X'[i,i] = 0}
        {cmd:.     quiet mata:  r   = `=`t'-`t0''*`m'+1::`=`t'-`t0''*`m'+`m'}
        {cmd:.     quiet mata:           st_store( r, "EX", rowsum(`X') )}
        {cmd:.     quiet mata:           st_store( r, "IM", colsum(`X')')}
        {cmd:.     quiet mata:  idx = selectindex( runiform(1,`mn'):>0.5)}
        {cmd:.     quiet mata: `X'  = vec(`X''); `X'[idx]=J(cols(idx),1,.)}
        {cmd:.     quiet mata: `X'  = colshape( `X',`p')}
        {cmd:.     quiet mata:           st_store( r, }{...}
{cmd:"EX_":+tokens("`iso2'"), `X')}
        {cmd:. {c )-}}
        * -- copies of the observed cells (the first pass fills EX_*)
        {cmd:. foreach v of varlist EX_* {c -(}}
        {cmd:.     quiet clonevar o`v' = `v'}
        {cmd:. {c )-}}

        * model and results
        * -- Stata variables to be updated
        {cmd:. quiet mata:   st_local("g", }{...}
{cmd:"g("+invtokens("EX_":+tokens("`iso2'"))+")")}
        * -- postestimation within by()
        {cmd:. local post  "postestimation(print_result)"}
        {cmd:. program define print_result}
        {cmd:.     display "observed X:"}
        {cmd:.     matlist X_obs,  format(%9.4f) nohalf}
        {cmd:.     display "X_hat: "}
        {cmd:.     matlist e(X),   format(%9.4f) nohalf}
        {cmd:.     estat ttest,   samplesize(30)}
        {cmd:. end}
        * -- preestimation within by()
        {cmd:. local pre   "preestimation(prepare_ci)"}
        {cmd:. program define prepare_ci}
        {cmd:.     quiet mata:     st_matrix("X_obs",      st_data(., "oEX_*"))}
        {cmd:.     quiet mata: _ = invtokens(strofreal(vec(st_data(., }{...}
{cmd:"_*_lb")'), "%21.0g")')}
        {cmd:.     quiet mata:  st_strscalar("lb", _)}
        {cmd:.     quiet mata: _ = invtokens(strofreal(vec(st_data(., }{...}
{cmd:"_*_ub")'), "%21.0g")')}
        {cmd:.     quiet mata:  st_strscalar("ub", _)}
        {cmd:. end}
        * -- prior information, dynamically generated
        {cmd:. local pi "ival(EX_*) ilowerbound(lb) iupperbound(ub)"}
        {cmd:. encode    iso2,   g(iso2id)}
        {cmd:. order     year      iso2id}
        {cmd:. local cv  =         invnormal(1 - (1 - c(level)/100) / 2)}
        {cmd:. foreach   var of    varlist  EX_* {c -(}}
        {cmd:.     quiet reg      `var' c.year##i.iso2id, vce(cluster iso2id)}
        {cmd:.     quiet predict _`var'_xb, xb}
        {cmd:.     quiet predict _`var'_se, stdp}
        {cmd:.     quiet g       _`var'_lb  =  0}
        {cmd:.     quiet g       _`var'_ub  =  _`var'_xb + `cv' * _`var'_se}
        {cmd:.     quiet replace _`var'_ub  =  . if  _`var'_ub  < 0}
        {cmd:.     quiet drop    _`var'_xb     _`var'_se}
        {cmd:. {c )-}}
        * -- estimation options
        {cmd:. local opt "l2 brow(EX) bcol(IM) exactdiagonal"}
        * -- two-step estimation
        {cmd:. forvalues  i=1/2 {c -(}}
        {cmd:.     di as  err "{bf:Step `i'}:"}
        {cmd:.     bysort year: tmpinvi full,`opt' `pi' `pre' `post' `g' }{...}
{cmd:update force}
        {cmd:. {c )-}}
        * -- clean-up
        {cmd:. drop  _EX_* oEX_*}

        * AP (TM) 4 x 5 table with known row and column sums, 10 known cells
        * (ival) and x >= 0: the missing cells are filled (update)
        {cmd:. clear}
        {cmd:. matrix X_true = (0, 0, 4.5, 2.7, 2.1 \ 0, 2.9, 0, 0, 6.2 \ }{...}
{cmd:0, 0, 9.8, 9.9, 1.1 \ 0, 0, 0, 0, 0)}
        {cmd:. mata: st_matrix("brow", rowsum(st_matrix("X_true"))); }{...}
{cmd:st_matrix("bcol", colsum(st_matrix("X_true"))')}
        {cmd:. input double(x1 x2 x3 x4 x5)}
        {cmd:. . . 4.5 . .}
        {cmd:. 0 2.9 . 0 6.2}
        {cmd:. 0 0 9.8 9.9 .}
        {cmd:. . . 0 . .}
        {cmd:. end}
        {cmd:. tmpinvi full, ival(x1-x5) brow(brow) bcol(bcol) lower(0) }{...}
{cmd:get(x1 x2 x3 x4 x5) update}
        {cmd:. list}
        {cmd:. display "step1: " e(step1) ", final: " e(final_status) ", }{...}
{cmd:rho = " %8.1e e(rho) ", fixed: " e(n_fixed)}
        {cmd:. mata: printf("max |X_hat - X_true| = %8.1e\n", }{...}
{cmd:max(abs(st_data(., "x1-x5") - st_matrix("X_true"))))}

        * AP (TM) 4 x 4 table with known totals and a noisy prior for the first
        * row (ival): static, programmatic (preestimation) and fixed-cell bounds
        {cmd:. clear}
        {cmd:. matrix X_true = (7.0, 4.7, 7.3, 6.8 \ 3.1, 5.5, 2.2, 8.4 \ }{...}
{cmd:6.0, 1.9, 4.4, 3.3 \ 2.5, 7.7, 5.1, 1.6)}
        {cmd:. mata: st_matrix("brow", rowsum(st_matrix("X_true"))); }{...}
{cmd:st_matrix("bcol", colsum(st_matrix("X_true"))')}
        {cmd:. input double(x1 x2 x3 x4)}
        {cmd:. 9.1 3.8 6.4 5.5}
        {cmd:. . . . .}
        {cmd:. . . . .}
        {cmd:. . . . .}
        {cmd:. end}
        {cmd:. quiet tmpinvi full, ival(x1-x4) brow(brow) bcol(bcol) lower(0)}
        {cmd:. display "(a) x >= 0: rho = " %6.4f e(rho) ", fixed = " }{...}
{cmd:e(n_fixed)}
        {cmd:. mata: st_matrix("e(X)")[1, .]}
        {cmd:. program define band_bounds}
        {cmd:.     quiet mata: v = vec(st_data(., "x1-x4")')}
        {cmd:.     quiet mata: st_strscalar("lb", }{...}
{cmd:invtokens(strofreal(editmissing(0.99 :* v, 0), "%21.0g")'))}
        {cmd:.     quiet mata: st_strscalar("ub", }{...}
{cmd:invtokens(strofreal(1.01 :* v, "%21.0g")'))}
        {cmd:. end}
        {cmd:. quiet tmpinvi full, ival(x1-x4) brow(brow) bcol(bcol) }{...}
{cmd:preestimation(band_bounds) ilowerbound(lb) iupperbound(ub)}
        {cmd:. display "(b) prior +- 1%: rho = " %6.4f e(rho) ", fixed = }{...}
{cmd:" e(n_fixed)}
        {cmd:. mata: st_matrix("e(X)")[1, .]}
        {cmd:. program define fixed_bounds}
        {cmd:.     quiet mata: v = vec(st_data(., "x1-x4")')}
        {cmd:.     quiet mata: st_strscalar("lb", }{...}
{cmd:invtokens(strofreal(editmissing(v, 0), "%21.0g")'))}
        {cmd:.     quiet mata: st_strscalar("ub", }{...}
{cmd:invtokens(strofreal(v, "%21.0g")'))}
        {cmd:. end}
        {cmd:. quiet tmpinvi full, ival(x1-x4) brow(brow) bcol(bcol) }{...}
{cmd:preestimation(fixed_bounds) ilowerbound(lb) iupperbound(ub)}
        {cmd:. display "(c) prior cells fixed: rho = " %6.4f e(rho) ", }{...}
{cmd:fixed = " e(n_fixed)}
        {cmd:. mata: st_matrix("e(X)")[1, .]}

        * Three 5 x 5 tables with incomplete prior information (ival), estimated
        * in a loop: the hooks report the share of missing cells and the outcome
        * of each CLSP fit
        {cmd:. clear}
        {cmd:. set seed 42}
        {cmd:. program define report_missing}
        {cmd:.     quiet mata: st_numscalar("share", mean(vec(st_data(., }{...}
{cmd:"x1-x5") :>= .)))}
        {cmd:.     display "missing = " %4.2f share}
        {cmd:. end}
        {cmd:. program define report_fit}
        {cmd:.     display "  step1 = " e(step1) ", final = " }{...}
{cmd:e(final_status) ", solver = " e(solver) ", rho = " %6.4f e(rho) ", }{...}
{cmd:fixed = " e(n_fixed)}
        {cmd:. end}
        {cmd:. forvalues t = 0/2 {c -(}}
        {cmd:.     clear}
        {cmd:.     quiet set obs 5}
        {cmd:.     quiet mata: X = 5 * runiform(5, 5) :* (runiform(5, 5) }{...}
{cmd::> 0.3)}
        {cmd:.     quiet mata: st_matrix("brow", rowsum(X)); }{...}
{cmd:st_matrix("bcol", colsum(X)' * (1 + 0.02 * `t'))}
        {cmd:.     quiet mata: V = X :/ (runiform(5, 5) :< }{...}
{cmd:0.4)                // missing cells: x / 0 = .}
        {cmd:.     quiet mata: (void) st_addvar("double", "x" :+ }{...}
{cmd:strofreal(1..5)); st_store(., "x" :+ strofreal(1..5), V)}
        {cmd:.     tmpinvi full, ival(x1-x5) brow(brow) bcol(bcol) }{...}
{cmd:lower(0) python preestimation(report_missing) postestimation(report_fit)}
        {cmd:. {c )-}}

        * AP (TM) 3 x 3 symmetric table with an asymmetric cell-specific bound
        * and a known cell: replacevalue(), keepestimates and update
        {cmd:. clear}
        {cmd:. matrix brow = (3 \ 5 \ 4)}
        {cmd:. matrix bcol = (3 \ 5 \ 4)}
        {cmd:. input double(x1 x2 x3)}
        {cmd:. . . .}
        {cmd:. 2 . .}
        {cmd:. . . .}
        {cmd:. end}
        {cmd:. quiet tmpinvi full, ival(x1-x3) brow(brow) bcol(bcol) }{...}
{cmd:lower(0) upper(. 0.1 . . . . . . .) symmetric keepestimates}
        {cmd:. matlist e(X), format(%9.4f) nohalf}
        {cmd:. quiet tmpinvi full, ival(x1-x3) brow(brow) bcol(bcol) }{...}
{cmd:lower(0) upper(. 0.1 . . . . . . .) symmetric get(x1 x2 x3) update}
        {cmd:. matlist e(X), format(%9.4f) nohalf}
        {cmd:. matlist e(replaced), nohalf}
        {cmd:. list}

        * AP (TM) 12 x 12 trade matrix with a zero diagonal and 30% of known
        * cells (ival), estimated as reduced models of (7, 7), i.e. 2 x 2 blocks
        * of 6 x 6 cells
        {cmd:. clear}
        {cmd:. set seed 123456789}
        {cmd:. quiet set obs 12}
        {cmd:. quiet mata: X = abs(rnormal(12, 12, 0, 1)) :* (1 :- }{...}
{cmd:I(12)); st_matrix("X_true", X)}
        {cmd:. quiet mata: st_matrix("brow", rowsum(X)); }{...}
{cmd:st_matrix("bcol", colsum(X)')}
        {cmd:. quiet mata: V = X :/ (runiform(12, 12) :< }{...}
{cmd:0.3)              // missing cells: x / 0 = .}
        {cmd:. quiet mata: (void) st_addvar("double", "x" :+ }{...}
{cmd:strofreal(1..12)); st_store(., "x" :+ strofreal(1..12), V)}
        {cmd:. program define report_block}
        {cmd:.     display "block " e(model_i) ": step1 = " e(step1) ", }{...}
{cmd:residual = " %8.1e e(residual)}
        {cmd:. end}
        {cmd:. tmpinvi 7 7, ival(x1-x12) brow(brow) bcol(bcol) lower(0) }{...}
{cmd:exactdiagonal postestimation(report_block) loop}
        {cmd:. display "sweeps: " e(sweeps) ", converged: " e(converged) }{...}
{cmd:", change = " %8.1e e(check_change) ", residual = " }{...}
{cmd:%8.1e e(check_residual)}
        {cmd:. mata: printf("max |row sums - brow| = %8.1e\n", }{...}
{cmd:max(abs(rowsum(st_matrix("e(X)")) - st_matrix("brow"))))}

{marker results}{...}
{title:Stored results}

{pstd}
{cmd:tmpinvi} stores the following in {cmd:e()}:

{synoptset 23 tabbed}{...}
{p2col 5 23 26 2: Scalars}{p_end}
{synopt:{cmd:e(N)}}number of observations in {cmd:e(sample)}{p_end}
{synopt:{cmd:e(r)}}number of refinement iterations performed in Step 1{p_end}
{synopt:{cmd:e(rcond)}}relative cutoff on the singular values ({bf:0}
       {hline 1} the default cutoff, {bf:-1} {hline 1} the
       tolerance){p_end}
{synopt:{cmd:e(tolerance)}}tolerance of the estimator{p_end}
{synopt:{cmd:e(alpha)}}weight {it:α} of the Step 2 objective{p_end}
{synopt:{cmd:e(rank)}}effective rank of {bf:A}{bf:Z}, i.e. the rank of
       {bf:A}ₖ{p_end}
{synopt:{cmd:e(rho)}}{it:ρ} = ‖{bf:b} − {bf:w}*‖₂, the smallest residual
       norm of the retained system {bf:A}ₖ under the bounds (missing with
       {bf:nofinal}){p_end}
{synopt:{cmd:e(residual)}}residual norm ‖{bf:b} − {bf:A}{bf:z}‖₂ on the
       original {bf:A}{p_end}
{synopt:{cmd:e(kappaC)}}condition number of [{bf:C}, {bf:S}, {bf:0}]{p_end}
{synopt:{cmd:e(kappaB)}}condition number of {bf:A}[{bf:C}, {bf:S},
       {bf:0}]⁺{p_end}
{synopt:{cmd:e(kappaA)}}condition number of {bf:A}{p_end}
{synopt:{cmd:e(rmsa)}}total RMSA of the constraint rows (after
       {cmd:estat corr}){p_end}
{synopt:{cmd:e(r2_partial)}}R² of the model rows {bf:M}{p_end}
{synopt:{cmd:e(nrmse)}}NRMSE of all rows of {bf:A}{p_end}
{synopt:{cmd:e(nrmse_partial)}}NRMSE of the model rows {bf:M}{p_end}
{synopt:{cmd:e(slack_sign)}}{bf:1} if the slacks of {bf:S} are
       non-negative, {bf:0} otherwise{p_end}
{synopt:{cmd:e(scale)}}{bf:1} if the columns of {bf:A}{bf:Z} are
       equilibrated, {bf:0} otherwise{p_end}
{synopt:{cmd:e(n_fixed)}}number of components of {bf:z} in the final
       working set of Step 1, i.e. fixed at a bound; it is not the number
       of binding bounds, since a free component can also end at a
       bound{p_end}
{synopt:{cmd:e(kkt_error)}}largest KKT violation of Step 1 (without
       bounds, of {bf:ẑ}₀, unweighted){p_end}
{synopt:{cmd:e(bound_error)}}largest bound violation of {bf:z}{p_end}
{synopt:{cmd:e(eq_error)}}equality error ‖{bf:A}ₖ{bf:z} − {bf:w}*‖₂ of
       Step 2 (missing with {bf:nofinal}){p_end}
{synopt:{cmd:e(converged)}}reduced model: {bf:1} if the sweeps met their
       stopping rule within {bf:sweeplimit()}, every block fit of the last
       sweep converged and no cell was replaced, {bf:0} otherwise (missing
       in the full model), copied from {helpb tmpinv} or {helpb tmpinvl2};
       the totals and the known values are not part of it (see
       {cmd:e(check_residual)}){p_end}
{synopt:{cmd:e(check_change)}}reduced model: the stopping criterion of the
       last sweep, in units of its tolerance (≤ 1: settled; missing in the
       full model){p_end}
{synopt:{cmd:e(check_residual)}}reduced model: the largest residual of a
       total or known value of {cmd:e(X)}, in units of its tolerance (≤ 1:
       met; missing if a cell was replaced and in the full model){p_end}
{p 8 8 2}(the scalars and macros of the CLSP model and all matrices except
{cmd:e(X)} and {cmd:e(replaced)} refer to the full model or to the block
{cmd:e(model_i)}; {cmd:e(sweeps)}, {cmd:e(converged)},
{cmd:e(check_change)} and {cmd:e(check_residual)} to the whole
table){p_end}

{p2col 5 23 26 2: Macros}{p_end}
{synopt:{cmd:e(cmdline)}}command passed to {helpb tmpinv} or {helpb tmpinvl2}
       (with {bf:ival()} as {bf:model()} and {bf:bval()}){p_end}
{synopt:{cmd:e(cmd)}}{cmd:tmpinv} or {cmd:tmpinvl2}{p_end}
{synopt:{cmd:e(estat_cmd)}}program used to implement {cmd:estat}{p_end}
{synopt:{cmd:e(title)}}title of the estimation{p_end}
{synopt:{cmd:e(model_i)}}position of the block loaded into {cmd:e()}
       ({bf:1} in the full model){p_end}
{synopt:{cmd:e(model_n)}}number of blocks ({bf:1} in the full model){p_end}
{synopt:{cmd:e(sweeps)}}number of block sweeps of the reduced model
       ({bf:.} in the full model){p_end}
{synopt:{cmd:e(reduced)}}{cmd:.ster} file of the blocks (reduced model,
       {helpb tmpinvl2}){p_end}
{synopt:{cmd:e(fit_id)}}identifier of the estimation
       ({helpb tmpinvl2}){p_end}
{synopt:{cmd:e(final)}}{bf:True} if Step 2 was requested, {bf:False}
       otherwise{p_end}
{synopt:{cmd:e(step1)}}status of Step 1: {bf:converged},
       {bf:bvls fallback} or {bf:not converged: }{it:reason}{p_end}
{synopt:{cmd:e(rho_source)}}source of {bf:w}*: {bf:pinv}, {bf:bvls} or
       {bf:skipped} (with {bf:nofinal}){p_end}
{synopt:{cmd:e(final_status)}}status of Step 2: {bf:optimal},
       {bf:optimal_inaccurate}, {bf:skipped} or
       {bf:fallback: }{it:reason}{p_end}
{synopt:{cmd:e(solver)}}solver of Step 2, e.g. {bf:OSQP},
       {bf:dual Newton (Mata)} or {bf:none (anchor feasible)}{p_end}
{synopt:{cmd:e(retry)}}reason of a retry with CLARABEL, or {bf:None}
       ({helpb tmpinv}){p_end}
{synopt:{cmd:e(polish)}}outcome of the polish of the {it:α} = 1 solution
       on its active set: {bf:True}, {bf:False} or {bf:None}
       ({helpb tmpinv}){p_end}
{synopt:{cmd:e(seed)}}random seed of {cmd:estat ttest}{p_end}
{synopt:{cmd:e(distribution)}}distribution of the simulated {bf:b} in
       {cmd:estat ttest, simulate}{p_end}

{p2col 5 23 26 2: Matrices}{p_end}
{synopt:{cmd:e(X)}}{it:m} × {it:p} fitted table (every cell from the fit;
       see {help tmpinvi##methods:Methods}){p_end}
{synopt:{cmd:e(replaced)}}{it:m} × {it:p} indicator of the cells of
       {cmd:e(X)} set to {bf:replacevalue()} ({bf:1}) or not ({bf:0}){p_end}
{synopt:{cmd:e(zhat0)}}unbounded Step 1 estimate {bf:ẑ}₀ =
       {bf:A}ₖ⁺{bf:b}, the anchor of Step 2{p_end}
{synopt:{cmd:e(zhat)}}Step 1 estimate {bf:ẑ}{p_end}
{synopt:{cmd:e(z)}}final solution {bf:z}; equals {bf:ẑ} if Step 2 is
       skipped or falls back{p_end}
{synopt:{cmd:e(x)}}variable component {bf:x} of {bf:z} as a matrix of
       the full model or of the block{p_end}
{synopt:{cmd:e(y)}}slack component ({bf:y}, {bf:y}ᵣ) of {bf:z}{p_end}
{synopt:{cmd:e(x_lb)}}lower bounds on the cells (missing if
       unbounded){p_end}
{synopt:{cmd:e(x_ub)}}upper bounds on the cells (missing if
       unbounded){p_end}
{synopt:{cmd:e(z_lower)}}lower sensitivity band of {bf:z}, based on
       {it:κ}({bf:A}){p_end}
{synopt:{cmd:e(z_upper)}}upper sensitivity band of {bf:z}, based on
       {it:κ}({bf:A}){p_end}
{synopt:{cmd:e(x_lower)}}lower sensitivity band of {bf:x}{p_end}
{synopt:{cmd:e(x_upper)}}upper sensitivity band of {bf:x}{p_end}
{synopt:{cmd:e(y_lower)}}lower sensitivity band of {bf:y}{p_end}
{synopt:{cmd:e(y_upper)}}upper sensitivity band of {bf:y}{p_end}

{p2col 5 23 26 2: Functions}{p_end}
{synopt:{cmd:e(sample)}}marks estimation sample{p_end}
{p2colreset}{...}

{pstd}
For {helpb tmpinv}, hidden results, listed by {cmd:ereturn list, all}, hold
the internal state:
{cmd:e(iteration_limit)}, {cmd:e(r_max)}, {cmd:e(tol_v)},
{cmd:e(rmsa_failures)} and {cmd:e(nrmse_ttest_failures)}; the matrices
{cmd:e(A)}, {cmd:e(rhs)}, {cmd:e(Z)}, {cmd:e(C_idx)}, {cmd:e(sv_discarded)},
{cmd:e(rmsa_i)}, {cmd:e(rmsa_d*)} and {cmd:e(nrmse_ttest)}; the fitted
(block) models {cmd:e(tmpinv)} and the flag {cmd:e(full)}, from which
{cmd:estat} and the replay reproduce the fit.

{pstd}
In addition, the following is stored in {cmd:r()}:

{synoptset 23 tabbed}{...}
{p2col 5 23 26 2: Macros}{p_end}
{synopt:{cmd:r(inverse)}}type of the generalized inverse
       ({bf:Moore-Penrose} or {bf:Bott-Duffin}){p_end}
{synopt:{cmd:r(x_bounds)}}bounds on the cells as displayed in the
       summary{p_end}

{p2col 5 23 26 2: Matrices}{p_end}
{synopt:{cmd:r(rmsa_i)}}summary statistics (min, max, mean, sd) of the
       RMSAᵢ after deleting each constraint row{p_end}
{synopt:{cmd:r(rmsa_dkappaC)}}summary statistics of the changes of
       {cmd:e(kappaC)} after deleting each constraint row{p_end}
{synopt:{cmd:r(rmsa_dkappaB)}}summary statistics of the changes of
       {cmd:e(kappaB)} after deleting each constraint row{p_end}
{synopt:{cmd:r(rmsa_dkappaA)}}summary statistics of the changes of
       {cmd:e(kappaA)} after deleting each constraint row{p_end}
{synopt:{cmd:r(rmsa_dnrmse)}}summary statistics of the changes of
       {cmd:e(nrmse)} after deleting each constraint row{p_end}
{synopt:{cmd:r(rmsa_dzhat)}}summary statistics of the changes of
       {cmd:e(zhat)} (L2 norm) after deleting each constraint row{p_end}
{synopt:{cmd:r(rmsa_dz)}}summary statistics of the changes of {cmd:e(z)}
       (L2 norm) after deleting each constraint row{p_end}
{synopt:{cmd:r(rmsa_dx)}}summary statistics of the changes of {cmd:e(x)}
       (L2 or Frobenius norm) after deleting each constraint row{p_end}
{synopt:{cmd:r(z_lower)}}summary statistics of the lower sensitivity band
       of {bf:z}{p_end}
{synopt:{cmd:r(z_upper)}}summary statistics of the upper sensitivity band
       of {bf:z}{p_end}
{synopt:{cmd:r(x_lower)}}summary statistics of the lower sensitivity band
       of {bf:x}{p_end}
{synopt:{cmd:r(x_upper)}}summary statistics of the upper sensitivity band
       of {bf:x}{p_end}
{synopt:{cmd:r(y_lower)}}summary statistics of the lower sensitivity band
       of {bf:y}{p_end}
{synopt:{cmd:r(y_upper)}}summary statistics of the upper sensitivity band
       of {bf:y}{p_end}
{p2colreset}{...}

{pstd}
The results in {cmd:r()} are updated when the command is replayed and are
replaced by any later r-class command, including {cmd:estat corr} and
{cmd:estat ttest}.

{marker warnings}{...}
{title:Warnings and troubleshooting}

{pstd}
{cmd:tmpinvi} displays the warnings of {bf:pytmpinv} and {bf:pyclsp} (Python
{it:RuntimeWarning}s and {it:UserWarning}s) as notes ({cmd:note: ...}) and
their input errors as error messages. The estimates are still returned after a
note. The outcome is recorded in {cmd:e(step1)} and {cmd:e(final_status)},
together with the achieved errors {cmd:e(kkt_error)}, {cmd:e(bound_error)} and
{cmd:e(eq_error)}.

{pstd}
A fit is usable as intended if {cmd:e(step1)} is {it:converged} or
{it:bvls fallback} and {cmd:e(final_status)} does not start with
{it:fallback}.

{pstd}
The notes, their meaning and remedies:

{phang}{bf:note: User-provided S is ignored in the reduced model.}{p_end}
{pmore}{cmd:slackvars()} was specified with a reduced model. {it:Remedy:}
fit the full model to use signed slacks.{p_end}

{phang}{bf:note: Reduced model: the block sweeps did not converge in …}
{bf:sweeps (largest change of a cell … times its tolerance…); increase}
{bf:sweep_limit.}{p_end}
{pmore}The last table is returned ({cmd:e(converged)} = {bf:0}); it may not
reproduce the totals. {it:Remedy:} increase {cmd:sweeplimit()} or use larger
blocks.{p_end}

{phang}{bf:note: Reduced model: after … sweeps, a total or known value of}
{bf:the table is unmet by … times its tolerance, although the row and}
{bf:column totals agree (…); compare with the full model.}{p_end}
{pmore}Known cells of {cmd:ival()} or bounds that conflict with the totals,
or sweeps that stopped far from the fit ({cmd:e(check_residual)} > 1).
{it:Remedy:} compare with the full model ({bf:full}), whose least-squares fit
shows whether the data conflict.{p_end}

{phang}{bf:note: Bounded least-squares active set did not converge}
{bf:(<reason>); using scipy BVLS}{p_end}
{pmore}The active-set method of the bounded Step 1 cycled ({it:cycle}),
reached {cmd:iterationlimit()} passes ({it:iteration_limit}) or failed the
KKT verification ({it:KKT error … > tol_g = …}).
{cmd:scipy.optimize.lsq_linear} solved the same problem, and its solution
passed the same verification; {cmd:e(step1)} is {it:bvls fallback}.
{it:Remedy:} usually none, since the result is a verified bounded
least-squares solution. If the note occurs often, equilibrate the columns
({cmd:scale}) or, for {it:iteration_limit}, increase
{cmd:iterationlimit()}.{p_end}

{phang}{bf:note: Bounded least-squares active set did not converge}
{bf:(<reason>; scipy BVLS: <error>); the last feasible estimate is}
{bf:kept}{p_end}
{pmore}Both methods failed. {cmd:e(zhat)} is the last feasible point of the
active-set method: it satisfies the bounds but is not a verified minimizer.
{cmd:e(step1)} is {it:not converged: <reason>}, and {cmd:e(kkt_error)}
reports its KKT violation. Step 2 is still run, but its target {bf:w}* is
then not the bounded least-squares fit. {it:Remedy:} do not use the
estimate as a least-squares solution; equilibrate the columns with
{cmd:scale} (or rescale the columns and the bounds before the fit) or
discard near-null directions with a larger {cmd:rcond()}. All cells of the
(block) model whose Step 1 failed are set to {cmd:replacevalue()} and marked in
{cmd:e(replaced)}, also if they lie within their bounds, unless
{cmd:keepestimates} is specified.{p_end}

{phang}{bf:note: the rows of a connected block of A differ in scale by a}
{bf:factor of … (> 1e+12): its small rows are met only to the rounding of}
{bf:its large ones, and their fit may be inaccurate}{p_end}
{pmore}The totals and known cells of one table (or block) differ in scale by
more than the supported range, e.g. cells or bounds of 10⁻⁹ next to totals
of 10⁴; see {help clspl2##warnings:Warnings in clspl2}. {it:Remedy:} fix
cells that are known to be 0 by bounds ({cmd:exactdiagonal}, or
{bf:ilowerbound()} = {bf:iupperbound()} = 0) instead of tiny upper bounds,
and check the small rows.{p_end}

{phang}{bf:note: Step 2 failed (<reason>); falling back to zhat}{p_end}
{pmore}The solution of Step 2 was not accepted: the solver raised an error,
returned a status other than {it:optimal} or {it:optimal_inaccurate} or
failed the verification ({it:verification failed: …} or, for the check of
the returned solution, {it:final verification failed: …}). With the default
solver for {it:α} = 1 (OSQP), this happens only after a retry with
CLARABEL. The Step 1 estimate is returned ({cmd:e(z)} = {cmd:e(zhat)}),
{cmd:e(final_status)} is {it:fallback: <reason>} and {cmd:e(residual)} is
that of {bf:ẑ}.{p_end}
{pmore}{it:Remedy:} the Step 1 estimate remains a (bounded) least-squares
solution, and only the selection by {it:α} is lost. Try {cmd:scale},
another solver ({cmd:solver(clarabel)}, {cmd:solver(ecos)} or
{cmd:solver(scs)}) or solver options in {cmd:cvxopt()}. Without active
bounds or signed slacks and with a diagonal {bf:Z}, Step 2 does not change
{bf:ẑ}, and {cmd:nofinal} skips it.{p_end}

{pstd}
With {cmd:l2} or {cmd:alpha(1)}, the notes of Step 1 and Step 2 are those of
{help tmpinvl2##warnings:tmpinvl2}.

{pstd}
The notes of {cmd:estat corr} and {cmd:estat ttest} are those of
{help clsp##warnings:clsp}. Invalid inputs (e.g. totals of the wrong
length, {cmd:model()} without {cmd:bval()}, malformed bounds, an invalid
specification of the reduced model or {cmd:symmetric} for a non-square
table) stop with an error message that names the problem.

{marker limitations}{...}
{title:Limitations}

{phang}{c -} {bf:Soft totals and known values.} The totals, the known values
(including the known cells of {cmd:ival()}) and the rows of
{cmd:zerodiagonal} are least-squares rows: in an
inconsistent system, they are traded off against each other and are in
general not met exactly, although an individual row may still be met
exactly. Exact restrictions are available only as bounds (non-negativity,
upper limits, fixed cells by equal bounds, {cmd:exactdiagonal}); signed
slacks ({cmd:slackvars()}) make a total an inequality only on its feasible
side.{p_end}
{phang}{c -} {bf:Reduced model.} If every block keeps the nonzero singular
directions needed for its least-squares update (as with the default
cutoff), the sweeps converge toward a least-squares fit of the full problem,
but not necessarily toward the minimum-norm (Step 2) solution of the full
model, so that the estimate differs from the full-model estimate when the
least-squares solution is not unique.{p_end}
{pmore}A cutoff {cmd:rcond()} applies to the singular values of each block
separately, so that the sweeps then fit another objective than the full
model with the same cutoff, and the result depends on the partition
{cmd:reduced()}. The tolerances of the sweeps scale with the cells, the
totals and the known values, so that the units of the table hardly change
the number of sweeps of a reduced model. The convergence is linear and can
be slow (one CLSP fit per block and sweep): the stopping rule allows for a
slow contraction, reaching {cmd:sweeplimit()} issues a note and a total or
known cell left unmet although the totals agree issues another
({cmd:e(check_residual)}).{p_end}
{pmore}The model rows must select cells; signed slacks and grouped totals
({it:i}, {it:j} > 1) are not supported; the stored diagnostics refer
to the block fits of the last sweep only ({cmd:e(model_i)},
{cmd:e(model_n)}).{p_end}
{phang}{c -} {bf:Symmetrization after the fit.} {cmd:symmetric} averages the
estimate with its transpose after the fit: asymmetric bounds can then be
violated (the cells concerned are set to {cmd:replacevalue()}), and known
cells are preserved only if their mirror cells are known with the same
values.{p_end}
{phang}{c -} {bf:Step 2 needs active bounds.} Without bounds (and signed
slacks), Step 2 returns the Step 1 estimate for every {it:α}.{p_end}
{phang}{c -} {bf:Heuristic diagnostics.} The t-tests, the sensitivity bands
and the correlogram are heuristic diagnostics without statistical coverage
(see {help clsp##limitations:Limitations} in {helpb clsp}).{p_end}
{phang}{c -} {bf:Fitted table versus completed data.} {cmd:e(X)} and
{cmd:get()} without {cmd:update} give the fitted table, not the observed
cells; {cmd:get(}{it:ival vars}{cmd:) update} gives the completed data. A
simulation that recovers the true table does not show that the data
identify it.{p_end}
{phang}{c -} {bf:Replay and estat after a fit.} Replay and {cmd:estat} call
{helpb tmpinvl2} or {helpb tmpinv} by the same rule as the estimation, not
by {cmd:e(cmd)}: after a fit by {helpb tmpinv}, the replay of a reduced
model needs {cmd:python}; after a fit by {helpb tmpinvl2}, {cmd:estat}
needs {cmd:l2}.{p_end}
{phang}{c -} {bf:Programs are run as written.} {cmd:preestimation()} and
{cmd:postestimation()} run arbitrary user-written Stata programs, which may
change the data in memory; {cmd:ilowerbound()} and {cmd:iupperbound()} name
scalars that such programs can set.{p_end}
{phang}{c -} {bf:Dense matrices.} All matrices are dense, and the number of
unknowns is {it:mp}: the canonical matrix of a full model has ({it:m} +
{it:p} + {it:l}) × {it:mp} entries, and its singular value decomposition
and the ({it:mp}) × ({it:mp}) projector {bf:Z} are computed and stored. The
Python implementation needs about 0.3 s and 20 MB for a 40 × 40 table and
4 s and 328 MB for an 80 × 80 table ({cmd:lowerbound(0)}); larger tables
require the reduced model or another method.{p_end}

{marker whatsnew}{...}
{title:What's new in version 2.1.0}

{pstd}
Version 2.1.0 works with {helpb tmpinv} and {helpb tmpinvl2} 2.1.0
({bf:pytmpinv} 5.1.0, and through it {bf:pyclsp} 5.1.0):

{p 8 10 2}
- reduced model: the new stored results {cmd:e(converged)},
{cmd:e(check_change)} and {cmd:e(check_residual)} of both commands (whether
the sweeps settled, and the stopping criterion of the last sweep and the
largest residual of a total or known value, each in units of its tolerance)
are available to the postestimation and kept after {bf:get()} and
{cmd:by};{p_end}
{p 8 10 2}
- through both commands, the bounds of {cmd:ilowerbound()} and
{cmd:iupperbound()} keep the numbers as typed, at full double precision;
they were rounded to 13 significant digits;{p_end}
{p 8 10 2}
- through both commands, the sweeps of the reduced model stop when the
change of every cell is within {bf:tolerance()} of its own scale (plus a
rounding floor; times {it:q}/(1 − {it:q}) while they contract slowly by a
factor {it:q}), instead of {bf:tolerance()}·max|{bf:X}|, which stopped small
cells next to large ones far from the fit without a note (a 4 × 4 table
diag(10⁸, 1, 1, 1) with its diagonal known, {bf:x} ≥ 0 and blocks {bf:3 3} at
0.40 instead of 1 on the diagonal); a total or known cell left unmet while the
row and column totals agree issues a note.{p_end}

{title:What's new in version 2.0.0}

{pstd}
Version 2.0.0 works with {helpb tmpinv} and {helpb tmpinvl2} 2.0.0 (the CLSP
5.0 methodology):

{p 8 10 2}
- the new options of both commands ({bf:exactdiagonal}, {bf:keepestimates},
{bf:noslacksign}, {bf:scale}, {bf:sweeplimit()} and, for {helpb tmpinv},
{bf:solver()}) are passed through, and {cmd:e(replaced)} and {cmd:e(sweeps)}
are available to the postestimation;{p_end}
{p 8 10 2}
- {bf:alpha()} takes a single value; with {bf:l2} or {bf:alpha(1)},
{bf:alpha()} is not passed to {helpb tmpinvl2}, and {bf:l2} with another
{bf:alpha()} produces an error;{p_end}
{p 8 10 2}
- {bf:loop} replays each block with the command that estimated the model
({helpb tmpinv} or {helpb tmpinvl2}); it always used {helpb tmpinv};{p_end}
{p 8 10 2}
- {bf:get()} with a single name created a wrong variable name; it now
creates {it:name}1, {it:name}2, ... for the columns of {cmd:e(X)};{p_end}
{p 8 10 2}
- with {bf:python}, {bf:if} and {bf:in} were not applied to the data passed to
{bf:pytmpinv} by {helpb tmpinv} (the whole dataset was used); this is fixed,
and an unknown option produces an error of {helpb tmpinv} or {helpb tmpinvl2}
instead of being ignored;{p_end}
{p 8 10 2}
- {bf:ival()} read the prior values from all observations; it now uses the
rows of the estimation sample ({bf:if}, {bf:in} and the rows with missing
totals, also when {bf:brow()}, {bf:bcol()} or {bf:slackvars()} is given as a
wildcard or a range), as {helpb tmpinv} and {helpb tmpinvl2} do;{p_end}
{p 8 10 2}
- one missing {bf:ival()} cell caused all the known cells to be ignored; a
missing cell is now an unknown cell, and the other cells are kept (also with
{bf:missingokay});{p_end}
{p 8 10 2}
- {cmd:e(sample)} was empty after {cmd:by} or {bf:get()}; it now marks the
observations of the last estimation;{p_end}
{p 8 10 2}
- {bf:get()} with {bf:replace} left the variables unchanged, and {bf:get()}
of new variables under {cmd:by} stopped at the second group; both are
fixed, and the variables created by {bf:preestimation()} no longer pass to
the next group;{p_end}
{p 8 10 2}
- with {bf:l2}, a reduced model without known cells failed, {cmd:e(sample)}
of a reduced model was empty and a later reduced fit replaced the blocks of
a stored one (see {helpb tmpinvl2}).{p_end}

{title:Author}

{pstd}
{bf:Ilya Bolotov}
{break}Prague University of Economics and Business
{break}Prague, Czech Republic
{break}{browse "mailto:ilya.bolotov@vse.cz":ilya.bolotov@vse.cz}

{pstd}
    Thanks for citing this software and my works on the topic:

{p 8 8 2}
Bolotov, I. (2026). TMPINVI: Stata module solving Interactive Tabular Matrix
    Problems via Pseudoinverse Estimation (TMPinvI) program is a wrapper for
    the TMPinv-estimator commands tmpinv and tmpinvl2 with options extending
    its functionality to pre/postestimation. Available from
    {browse "https://ideas.repec.org/c/boc/bocode/s459294.html"}.

{p 8 8 2}
Bolotov, I. (2025). CLSP: Linear Algebra Foundations of a Modular Two-Step
    Convex Optimization-Based Estimator for Ill-Posed Problems. Mathematics,
    13(21), 3476. Available from
    {browse "https://doi.org/10.3390/math13213476"}.
