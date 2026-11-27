* CERTIFICATION FILE for tmpinvi 2.0.0
* (reference values computed with pytmpinv 5.0.0 at alpha = 1)
version 16.0
clear all
set more off

matrix br = (11.293473730885012 \ 11.86020619976148 \ 7.143808765659245 \  ///
    15.811195727382742)
matrix bc = (9.420714763578939 \ 8.705620004281265 \ 10.57778246198335 \  ///
    8.35812861626579 \ 9.046438577579138)
mata: st_matrix("M", I(20)[(1,7,14),.])
matrix bv = (2.8003818664186677 \ -0.1789387817377011 \ 1.8803052235305864)
matrix wr = (20.54644571490745 \ 15.995013676674768 \ 29.49055834258027 \  ///
    23.220457488987407 \ 22.161015035287402 \ 30.24605603111141 \  ///
    24.876516853453428 \ 17.7687714020979 \ 29.711884072227026)
matrix wc = (19.077679653525607 \ 26.43272531116465 \ 20.960901514312987 \  ///
    17.68028381251621 \ 21.707123041970657 \ 22.146058977340925 \  ///
    21.38102320811931 \ 21.371351861670348 \ 26.4003032873859 \  ///
    16.85926794932048)
mata: st_matrix("Mw", I(90)[(4,18,41,78),.])
matrix bw = (0.21971003980691683 \ 0.018671210260379767 \  ///
    3.0252812691492563 \ 1.8609263628260198)

* reference solutions (those of tmpinv_certification.do)
matrix X1_ref = ( ///
    2.8003818664186677, 3.0, 2.9726725057316283, 0.414818261128039, ///
    2.207000563529519 \ 3.0, 0.0, 3.0, 2.9616056656843295, 3.0 \  ///
    0.5189334312374316, 2.60422053835842, 1.5037104903288852, ///
    1.8803052235305844, 0.7380385481267749 \ 3.0, 3.0, 3.0, 3.0, 3.0)
matrix X2_ref = ( ///
    0.0, 2.8655505273389985, 3.117573472494093, 3.0983708887534815, ///
    2.2119788422984477 \  ///
    3.1636186378522613, 0.0, 3.2071282586151595, 3.18792567487455, ///
    2.301533628419516 \  ///
    2.047525015615474, 1.839011691223278, 0.0, 2.071832052637762, ///
    1.1854400061827277 \  ///
    4.2095711101112006, 4.001057785719004, 4.253080730874098, 0.0, ///
    3.3474861006784553)
matrix X3_ref = ( ///
    1.7780737751902156, 2.95110144451277, 2.3431210226403585, ///
    0.21971003980691653, 2.345650814870961, 2.394421474356545, ///
    1.8779951750029638, 2.6959275839773995, 2.435692961588136, ///
    1.5047514435720117 \  ///
    1.3749353373174475, 2.5479630066400025, 1.9399825847675902, ///
    1.9168966868837876, 1.5250661709275086, 1.5738368304130925, ///
    1.7451779218709529, 0.01867121026037934, 2.3028757084561264, ///
    1.0496082397487065 \  ///
    2.1986693810709017, 3.3716970503934567, 2.7637166285210446, ///
    3.2664511534743417, 2.874620637518064, 2.9233912970036484, ///
    2.7724064377702433, 3.590338846744681, 3.3301042243554173, ///
    2.399162706339301 \  ///
    1.802527075427303, 2.928303216237188, 2.32032279436479, ///
    1.9071481566579493, 2.3545747377084387, 2.403345397194028, ///
    2.3683700547942137, 2.367295460744322, 2.9260678413794, ///
    1.8425027581074387 \  ///
    3.0252812691492568, 2.1580097513211838, 1.5500293294487868, ///
    1.801203911287961, 2.248630492338451, 2.29740115182404, ///
    2.2624258094242116, 2.2613512153743205, 2.8201235960093975, ///
    1.7365585127374552 \  ///
    2.5050869296397087, 3.6308630704495948, 3.0228826485771974, ///
    2.6097080108703414, 3.0571345919208306, 3.1059052514064205, ///
    3.0709299090066122, 3.0698553149567207, 3.6286276955917978, ///
    2.545062612319849 \  ///
    2.216494360225602, 3.033721655518828, 2.4257412336464177, ///
    2.062134562636117, 2.5095611436866134, 2.5583318031721953, ///
    2.499078280145498, 2.511724575741731, 3.056776066730668, ///
    2.0029531679259382 \  ///
    1.476580444586032, 2.2938077398792585, 1.685827318006847, ///
    1.3513600175005662, 1.7987865985510625, 1.8475572580366437, ///
    1.8020246246560718, 1.8609263628260195, 2.359722411241243, ///
    1.2921786227903345 \  ///
    2.70003108210296, 3.5172583773961867, 2.909277955523775, ///
    2.5456712845134786, 2.9930978655639753, 3.0418685250495563, ///
    2.9826150020228686, 2.995261297619102, 3.5403127886080386, ///
    2.4864898898032637)

* both back ends: the Python-based tmpinv (default) and tmpinvl2 (l2)
foreach s in python l2 {
	loc cmd = cond("`s'" == "l2", "tmpinvl2", "tmpinv")
	quietly tmpinvi full, brow(br) bcol(bc) model(M) bval(bv)				///
		lowerbound(0) upperbound(3) `s'
	assert "`e(cmd)'" == "`cmd'"
	assert mreldif(e(X), X1_ref) < 1e-7
	quietly tmpinvi full, brow(br) bcol(bc) exactdiagonal lowerbound(0) `s'
	assert "`e(cmd)'" == "`cmd'"
	assert mreldif(e(X), X2_ref) < 1e-7
	quietly tmpinvi 4 4, brow(wr) bcol(wc) model(Mw) bval(bw)				///
		lowerbound(0) `s'
	assert "`e(cmd)'" == "`cmd'"
	assert mreldif(e(X), X3_ref) < 1e-7
	assert "`e(sweeps)'" == "10"
}

* alpha(1) selects tmpinvl2; l2 with another alpha() is an error
quietly tmpinvi full, brow(br) bcol(bc) model(M) bval(bv) lowerbound(0)		///
	upperbound(3) alpha(1)
assert "`e(cmd)'" == "tmpinvl2"
capture tmpinvi full, brow(br) bcol(bc) l2 alpha(0.5)
assert _rc == 198

* get() with a single name (c1-c5)
clear
set obs 4
quietly tmpinvi full, brow(br) bcol(bc) model(M) bval(bv) lowerbound(0)		///
	upperbound(3) get(c)
mkmat c1-c5, matrix(G)
assert mreldif(G, e(X)) < 1e-6

* sample (if is passed on to tmpinv) and errors (an unknown option)
clear
quietly set obs 3
generate double b4 = cond(_n <= 2, 1, 100)
quietly tmpinvi full if _n <= 2, brow(b4) bcol(b4) python
matrix X_ref = J(2, 2, 0.5)
assert e(N) == 2 & mreldif(e(X), X_ref) < 1e-12
capture tmpinvi full if _n <= 2, brow(b4) bcol(b4) python auditbogus
assert _rc == 198
capture tmpinvi full if _n <= 2, brow(b4) bcol(b4) auditbogus
assert _rc == 198
clear

* ival_sample (ival() rows follow if, in and missing totals; both back ends)
quietly set obs 4
generate double t5 = 1
generate double v1 = 0.5
generate double v2 = 0.5
matrix X_ref = J(2, 2, 0.5)
foreach b in python l2 {
	quietly tmpinvi full if _n <= 2, brow(t5) bcol(t5) ival(v1 v2) `b'
	assert mreldif(e(X), X_ref) < 1e-12
	quietly tmpinvi full in 1/2, brow(t5) bcol(t5) ival(v1 v2) `b'
	assert mreldif(e(X), X_ref) < 1e-12
}
quietly replace t5 = . in 3/4
quietly tmpinvi full, brow(t5) bcol(t5) ival(v1 v2) l2
assert mreldif(e(X), X_ref) < 1e-12
clear

* e_sample (kept through by and get())
quietly set obs 4
generate double t6 = 1
generate byte g6 = ceil(_n / 2)
foreach b in python l2 {
	quietly bysort g6: tmpinvi full, brow(t6) bcol(t6) `b'
	quietly count if e(sample)
	assert e(N) == 2 & r(N) == 2
	quietly count if e(sample) & g6 == 2
	assert r(N) == 2
	quietly tmpinvi full, brow(t6) bcol(t6) `b' get(x`b')
	quietly count if e(sample)
	assert e(N) == 4 & r(N) == 4
}
clear

* partial_prior (wildcard totals; a missing ival() cell is an unknown cell)
quietly set obs 4
generate double t7 = cond(_n <= 2, 1, .)
generate double v1 = cond(_n == 1, ., 0.8)
generate double v2 = cond(_n == 1, 0.8, 0.2)
matrix X_ref = (0.2, 0.8 \ 0.8, 0.2)
foreach b in python l2 {
	quietly tmpinvi full, brow(t7*) bcol(t7*) ival(v1 v2) `b'
	assert e(N) == 2 & mreldif(e(X), X_ref) < 1e-10
}
quietly tmpinvi full in 1/2, brow(t7) bcol(t7) ival(v1 v2) python missingokay
assert mreldif(e(X), X_ref) < 1e-10
clear

* get_export (replace, new variables under by, a reduced model without M)
quietly set obs 4
generate double t8 = 1
generate byte g8 = ceil(_n / 2)
generate double x1 = -9
generate double x2 = -9
matrix X4_ref = J(4, 4, 0.25)
foreach b in python l2 {
	quietly tmpinvi full if g8 == 1, brow(t8) bcol(t8) get(x) replace `b'
	quietly count if e(sample)
	assert r(N) == 2 & abs(x1 - cond(g8 == 1, 0.5, -9)) < 1e-10
	quietly replace x1 = -9
	quietly bysort g8: tmpinvi full, brow(t8) bcol(t8) get(y`b') `b'
	assert abs(y`b'1 - 0.5) < 1e-10 & abs(y`b'2 - 0.5) < 1e-10
	quietly tmpinvi 3 3, brow(t8) bcol(t8) `b'
	quietly count if e(sample)
	assert r(N) == 4 & mreldif(e(X), X4_ref) < 1e-10
}
clear

* by_hook (the variables of preestimation() do not pass to the next group)
capture program drop cert_totals
program define cert_totals
	generate double total = 1
end
quietly set obs 6
generate byte g9 = ceil(_n / 2)
foreach b in python l2 {
	quietly bysort g9: tmpinvi full, brow(total) bcol(total) `b'			///
		preestimation(cert_totals) get(z`b')
	assert abs(z`b'1 - 0.5) < 1e-10 & abs(z`b'2 - 0.5) < 1e-10
	capture confirm variable total
	assert _rc == 111
}
program drop cert_totals
clear
di as res _n "tmpinvi: all certification checks passed"
