*! version 2.0.0  27nov2026  I I Bolotov
program define tmpinvi, eclass byable(recall)
	version 16.0
	/*
		This program is a wrapper for the TMPinv-estimator commands tmpinv and  
		tmpinvl2 with options extending its functionality to pre/postestimation.
		The Tabular Matrix Problems via Pseudoinverse Estimation (TMPinv) is a  
		two-stage estimation method that reformulates structured table-based    
		systems - such as allocation problems, transaction matrices, and        
		input–output tables - as structured least-squares problems. Based on the
		Convex Least Squares Programming (CLSP) framework, TMPinv solves systems
		with row and column constraints, block structure, and optionally reduced
		dimensionality by (1) constructing a canonical constraint form and      
		applying a pseudoinverse-based projection, with the bounds on the cells
		enforced exactly, followed by (2) a verified convex-programming
		correction (e.g., via Lasso, Ridge, or Elastic Net). The reduced model
		is estimated by block-coordinate (Gauss–Seidel) sweeps.

		Author: Ilya Bolotov, MBA, Ph.D.
		Date: 27 November 2026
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
		if (              "`python'" != ""  & "`l2'" != ""               ) {
			di as err "must specify either {bf:python} or {bf:l2} option"
			exit 198
		}
		// switch result and print summary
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
	// adjust and preprocess options                                            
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
	// generate merge index and preserve for eventual changes in data           
	if ("`get'"      != ""       |  "`_byvars'"  != ""    )					///
	g long `id' = _n
	if ("`get'"      != ""       |  "`_byvars'"  != ""    )					///
	preserve
	// manually process _byindex() in the absence of marksample                 
	if ("`_byvars'"                              != ""    )					///
	qui keep   if  `_byindex'    == _byindex()
	// run preestimation command/program (= multiple commands)                  
	if trim(`"`preestimation'"'  )               != ""    {
			  `preestimation'
	}
	// perform estimation (ival() on the rows of the sample of tmpinv/tmpinvl2)
	if ("`ival'"                                 != ""    )                   {
		_mark  `if' `in', touse(`touse') `options'
		mata:  `bval' = vec(st_data(., "`ival'", "`touse'")')
		mata:  st_local("f_mi", strofreal(all(`bval' :>= .)))
		if ("`f_mi'"                             == "0"   )               {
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
	// run postestimation command/program (= multiple commands)                 
	if trim(`"`postestimation'"')                != ""    {
		if ( "`loop'"     != ""  &  "`e(full)'"  != "True")                   {
			forval i =  1/`e(model_n)'  {
			   qui `e(cmd)', red(`i')
			  `postestimation'
			}
		}
		else  `postestimation'
	}
	// keep e(sample) through restore and the drop of the temporary variables
	qui g byte `es' = e(sample)
	// generate, update, or replace a varlist from e(X)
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
	// restore (keeping the index, the sample and get(), not the variables of
	// preestimation()) and make eventual changes in data with the help of merge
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
	// the sample of tmpinv and tmpinvl2: [if] [in] and markout of the totals
	syntax [if] [in], TOUSE(name) [BROW(string) BCOL(string)				///
		Slackvars(string) MISSingokay *]
	mark                `touse'  `if' `in'
	if ("`missingokay'"  != ""                            )      exit
	foreach name in      slackvars   brow   bcol                              {
		cap unab vars : ``name''                       // as tmpinv does
		if ! _rc markout `touse' `vars'
	}
end
