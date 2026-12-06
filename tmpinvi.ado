*! version 2.1.0  05dec2026  I I Bolotov
program define tmpinvi, eclass byable(recall)
	version 16.0
	/*
		tmpinvi is a wrapper for tmpinv (Python) and tmpinvl2 (Mata), which
		estimate Tabular Matrix Problems via Pseudoinverse Estimation (TMPinv),
		an application of Convex Least Squares Programming (CLSP) to tables with
		known row and column totals. It adds prior cell values from variables
		(ival()), bounds from string scalars (ilowerbound(), iupperbound()),
		programs run before and after the estimation (preestimation(),
		postestimation()) and the export of the fitted table e(X) to variables
		(get()).

		tmpinvl2 is called with l2, or with alpha(1) unless python is specified;
		tmpinv otherwise. The results of tmpinv and tmpinvl2 in e() are kept,
		e.g. e(sweeps), e(converged), e(check_change) and e(check_residual) of
		a reduced model.

		Author: Ilya Bolotov, MBA, Ph.D.
		Date: 5 December 2026
	*/
	tempfile tmpf
	tempname M bval solution
	tempvar  id touse es
	// replay last result
	if replay() {
		if _by() {
			error 190
		}
		cap conf mat e(x)
		if _rc {
			di as err "results of tmpinv not found"
			exit 301
		}
		syntax, [REDuced(numlist int max=1 >=-`e(model_n)' <=`e(model_n)')	///
				 PYthon L2]
		if (              "`python'" != ""  & "`l2'" != ""               )    {
			di as err "must specify either {bf:python} or {bf:l2} option"
			exit 198
		}
		// load the (block) fit and display the summary
		loc tmpinv = cond("`python'" == "", "tmpinvl2",          "tmpinv")
		`tmpinv', `= cond("`reduced'"!= "", "reduced(`reduced')",      "")'
		exit 0
	}
	// syntax
	syntax																	///
	[anything] [if] [in], [													///
		PYthon L2 IVAL(varlist) ILOWERbound(name) IUPPERbound(name)			///
		PREestimation(string asis) POSTestimation(string asis) LOOP			///
		Get(namelist) DOUBLE UPdate REPLACE FORCE FORmat(string) *			///
	]
	// check the options
	if ("`python'"   != ""       &  "`l2'"       != ""    )                   {
		di as err "must specify either {bf:python} or {bf:l2} option"
		exit 198
	}
	if ("`ilowerbound'"                          != ""    )					///
	loc   ilowerbound = "=`ilowerbound'"
	if ("`iupperbound'"                          != ""    )					///
	loc   iupperbound = "=`iupperbound'"
	if ("`format'"   != ""                                )                   {
		conf fo `format'
	}
	// a merge index, and preserve: get() and by: change the data
	if ("`get'"      != ""       |  "`_byvars'"  != ""    )					///
	g long `id' = _n
	if ("`get'"      != ""       |  "`_byvars'"  != ""    )					///
	preserve
	// by: keep the current group (byable(recall) without marksample)
	if ("`_byvars'"                              != ""    )					///
	qui keep   if  `_byindex'    == _byindex()
	// preestimation(): a command or a program of several commands
	if trim(`"`preestimation'"'  )               != ""                        {
			  `preestimation'
	}
	// estimate; ival() is read on the rows of the sample of tmpinv/tmpinvl2,
	// and its known cells become model() and bval()
	if ("`ival'"                                 != ""    )                   {
		_mark  `if' `in', touse(`touse') `options'
		mata:  `bval' = vec(st_data(., "`ival'", "`touse'")')
		mata:  st_local("f_mi", strofreal(all(`bval' :>= .)))
		if ("`f_mi'"                             == "0"   )                   {
			// a missing cell is an unknown cell (also with missingokay)
			mata:   st_matrix("`M'",    select(I(rows(`bval')),				///
				                               rownonmissing(`bval')))
			mata:   st_matrix("`bval'", select(`bval', rownonmissing(`bval')))
			loc options =ustrregexrf(`"`options'"',  "mod[^)]+[)]", "")   + ///
												"     mod(`M'         )"
			loc options =ustrregexrf(`"`options'"', "bval[^)]+[)]", "")   + ///
												"    bval(`bval'      )"
		}
		cap mata: mata drop `bval'
	}
	if ("`ilowerbound'"                          != ""    )                   {
		conf    sca     `=substr( "`ilowerbound'",   2,  .)'
		loc options =ustrregexrf(`"`options'"',"lower[^)]+[)]", ""   )    + ///
											"   lower(``ilowerbound'')"
	}
	if ("`iupperbound'"                          != ""    )                   {
		conf    sca     `=substr( "`iupperbound'",   2,  .)'
		loc options =ustrregexrf(`"`options'"',"upper[^)]+[)]", ""   )    + ///
											"   upper(``iupperbound'')"
	}
	loc tmpinv = cond("`python'" == ""         & ("`l2'"     != ""        | ///
					  ustrregexm(`"`options'"',"alpha[(]\s*1[.0]*\s*[)]")), ///
					  "tmpinvl2", "tmpinv"                                )
	if ("`tmpinv'"   == "tmpinvl2"                        )                   {
		if  ustrregexm(`"`options'"', "alpha[(]")          &				///
		  ! ustrregexm(`"`options'"', "alpha[(]\s*1[.0]*\s*[)]")              {
			di as err "tmpinvl2 solves Step 2 at alpha = 1; specify "		///
					  "{bf:python} for other values of alpha()"
			exit 198
		}
		loc options =ustrregexrf(`"`options'"', "alpha[(][^)]*[)]",    "")
	}
	qui which `tmpinv'
			  `tmpinv' `anything'  `if' `in',  `options'
	conf mat  e(X)
	// postestimation(): as preestimation(), for every block with loop
	if trim(`"`postestimation'"')                != ""                        {
		if ( "`loop'"     != ""  &  "`e(full)'"  != "True")                   {
			forval i =  1/`e(model_n)'  {
			   qui `e(cmd)', red(`i')
			  `postestimation'
			}
		}
		else  `postestimation'
	}
	// a copy of e(sample) that survives restore and the temporary variables
	qui g byte `es' = e(sample)
	// get(): new, updated or replaced variables from the columns of e(X)
	if ("`get'"      != ""                                )                   {
		loc  n :    word count     `get'
		if (`n'  >  1            & `n'  != `: colsof e(X)')                   {
			di as err  "get() varlist must match the number of columns in e(X)"
			error 198
		}
		if (`n'  == 1                                     )					///
		mata: st_local("get",                                               ///
			           invtokens("`get'" :+                                 ///
			           strofreal(1..cols(st_matrix("e(X)")))          ))
		// by: the variables created by the first group are updated by the next
		if ("`_byvars'" != "" & "`update'`replace'" == "" & _byindex() > 1) ///
		loc  update      update
		mata:    `solution' = st_matrix("e(X)")
		qui keep  if e(sample)
		getmata   (`get')=`solution', `double' `update' `replace' `force'
		mata:     mata drop                  `solution'
		if (    "`format'" != "") format `format' `get'
	}
	// restore and merge back the index, the sample and get(), not the
	// variables of preestimation(); update fills only missing values
	if ("`get'"      != ""       |  "`_byvars'"  != ""    )                   {
		qui keep  `id' `es' `get'
		qui save `tmpf', replace
		restore
		if ("`replace'"                          != ""    )					///
		loc  update      update
		qui merge 1:1   `id' using   `tmpf',       `update' `replace'  nogen
		qui replace     `es' = 0     if mi(`es')
	}
	cap drop  `id'
	cap drop  `touse'
	cap eret  repost, esample(`es')
end

program define _mark
	version 16.0
	// the sample of tmpinv and tmpinvl2: [if] [in] and, unless missingokay,
	// markout of slackvars(), brow() and bcol()
	syntax [if] [in], TOUSE(name) [BROW(string) BCOL(string)				///
		Slackvars(string) MISSingokay *]
	mark                `touse'  `if' `in'
	if ("`missingokay'"  != ""                            )      exit
	foreach name in      slackvars   brow   bcol                              {
		cap unab vars : ``name''                       // as tmpinv does
		if ! _rc markout `touse' `vars'
	}
end
