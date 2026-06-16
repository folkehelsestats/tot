*******************************************************************************
*	Importere ARN-omsetning fra Excel, klargjøre fil samt,
*	estimere omsetning for Haugesund i kg for tobakk.
*
*  Formål:  Importere tall fra ARN-omsetning. Fila estimerer også omsetning 
*			for ved å sammenligne tre estimeringsmetoder 
*			for manglende liter-tall ved Haugesund Q1 2023 og del 1 av Q2 2023.
*
*  Metoder:
*    M1  — Sesongfaktor: kg/enhet_antall beregnet fra kjente perioder,
*           multiplisert med faktisk enhet_antall for ukjente perioder.
*           enhet_antall finnes for alle kvartal og alle år. Estimatene er for
*			brennevin estimert med vekter for omsetning etter undergrupper.

*  Validering av M1, M2 og M3:
*    Modellene estimeres på 2024-data og predikerer Q3/Q4 2023
*    som vi har faktiske observasjoner for.
*    Predikasjonsfeil måles med MAPE per Gruppe.
*
*  Opprettet av: Bente Øvrebø, Hdir, 2025.
*  Utarbeidet ved hjelp av Claude.ai og Copilot.
*******************************************************************************

clear all

cd "O:\Prosjekt\Rusdata\Omsetning\Taxfree_originalfiler\Airport Retail Norway\"

********************************************************************************
** STEG 1: Import og rens ARN 2023-2025
********************************************************************************

import excel "ARN 2023-2025.xlsx", sheet("Ark1") firstrow clear

capture confirm variable År
if !_rc {
    gen Kvt = yq(År, Kvartal)
    drop År Kvartal
}
format %tq Kvt
label var Kvt "Kvartal"

drop if Flyplass == ""

/* Fjerner alkohol og beholder tobakksprodukter*/
drop if Varegruppe == "Grand Total"
drop if Varegruppe == "Cigarette paper"

gen Gruppe = ""
replace Gruppe = "AllTobakk" if Varegruppe == "300 - Tobacco"
replace Gruppe = "Sigaretter" if Varegruppe == "Cigarettes Duty Free"
replace Gruppe = "Sigarer" if Varegruppe == "Cigars & Cigarillo DF"
replace Gruppe = "Snus" if Varegruppe == "Snus"
replace Gruppe = "Tobakk" if Varegruppe == "Tobacco  DF"

drop if Gruppe == ""
drop liter




/* Variabel som markerer "annerledes leveranse"*/
gen antall_leveranse = 0
replace antall_leveranse = 1 if Varegruppe == "300 - Tobacco"
label var antall_leveranse "1 = kun antall, mangler kg"

replace kg = 0 if kg == . & antall_leveranse == 0
replace enhet_antall = 0 if enhet_antall == . & antall_leveranse == 0

/* Retter i Utsalgsvariabel og renamer variabler */
replace Utsalg = "Ankomst" if Utsalg == "Arrival"
replace Utsalg = "Avgang"  if Utsalg == "Departure"
replace Utsalg = "Total"   if Utsalg == ""
replace Utsalg = "Total"   if Utsalg == "Nonschengen"

rename Flyplass Lufthavn
label var Lufthavn "Lufthavn"

gen k_nr = quarter(dofq(Kvt))
label var k_nr "Kvartalsnummer (1–4)"

********************************************************************************
/* Figur med omsetning av de ulike varegruppene for Haugesund per kvartal */
/*
** Haugesund
	twoway ///
	 (line kg Kvt, lpattern(solid) lcolor(blue)) ///
		if Lufthavn == "Haugesund", ///
		by(Varegruppe, yrescale) ///
		title("Haugesund") ///
		xlabel(, angle(45)) 

** 
	twoway ///
	 (line kg Kvt, lpattern(solid) lcolor(blue)) ///
		if Lufthavn == "Kristiansand", ///
		by(Varegruppe, yrescale) ///
		title("Kristiansand") ///
		xlabel(, angle(45)) 
*/
********************************************************************************


********************************************************************************
** Estimerer fordeling av varegrupper og kg-faktor (fra antall) per varegruppe 


** DEL 1: Estimere kg fra antall for 2023q1 og deler av 2023q2
**
**  For alle ARN-rader med antall_leveranse == 0 (faktisk kg tilgjengelig):
**  beregn kg/enhet_antall per Varegruppe for 2024
********************************************************************************


** 1a. Faktor per varegruppe per kvartal for Haugesund hvor vi har dette. 
preserve 

drop if Kvt >= tq(2025q1) // bruker nærmeste år (2024) i estimering
drop if Kvt <= tq(2023q4)


keep if Lufthavn == "Haugesund"         ///
         & antall_leveranse == 0             ///
         & kg > 0
		 
		 
gen faktor_sub = kg / enhet_antall // gir oss faktor per gruppe og kvartal

/*
/* Hvis vi skal ha faktor per år, ikke per kvartal */
    collapse (mean) faktor_sub (count) n_obs = faktor_sub, by(Gruppe)

*/		 
		
    label var faktor_sub "kg/enhet_antall per underkategori per kvt"
 

    display as text _newline "=== Størrelse per underkategori (Haugesund) ==="
    list Gruppe faktor_sub k_nr, noobs

	
save "faktor_sub_tob", replace

restore 


** 1b. Fra 2024 for Haugesund, finn fordelingen av antall solgt per varegruppe.
preserve 

drop if Kvt >= tq(2025q1) // bruker nærmeste år (2024) i estimering
drop if Kvt <= tq(2023q4)


keep if Lufthavn == "Haugesund"         ///
         & antall_leveranse == 0             ///
         & enhet_antall > 0

    /* Summer antall per underkategori per kvartalsnummer */
    collapse (sum) ant_sub = enhet_antall, by(Gruppe k_nr)

    /* Summer total Brennevin-antall per kvartalsnummer */
    bysort k_nr: egen ant_total = sum(ant_sub)

	 /* Sesongandel */
    gen andel = ant_sub / ant_total
    label var andel "Andel av tobakksenheter i dette kvartalsnummeret"

    /* Kontroll: andelene skal summere til 1 per k_nr */
    bysort k_nr: egen sum_andel = sum(andel)
    assert abs(sum_andel - 1) < 0.001 // Assert: 
	** Assert verifies that exp is true.  
	** If it is true, the command produces no output. 

    display as text _newline "=== Sesongandel per underkategori og kvartalsnummer ==="
    list k_nr Gruppe andel, sepby(k_nr) noobs


	keep Gruppe k_nr andel
	
    save "andel_sesong_tob", replace

merge m:1 Gruppe k_nr using "faktor_sub_tob", keep(match) nogenerate

gen new = 1

save "andel_faktor_tob", replace

restore

** 1c. Lager fil med kg og antall-estimatene kun for Haugesund som skal appendes


preserve 
** Legger til varegrupper som skal estimeres siden vi vil ha det på et mer detaljert nivå en "tobacco"
keep if Lufthavn == "Haugesund"
gen n = 3
expand n if antall_leveranse == 0 & Kvt == tq(2023q2) & Lufthavn == "Haugesund"
gen idx = _n
gen new = 0
replace new = 1 if idx >= 47

replace kg = . if new == 1
replace enhet_antall = . if new == 1
replace Kvt = tq(2023q1) if idx == 47
replace Kvt = tq(2023q1) if idx == 49
replace Kvt = tq(2023q1) if idx == 51
replace Kvt = tq(2023q1) if idx == 53

/* Kobler på andel og faktor for tobakk basert på q1 og q2 2024 */
merge m:m new Gruppe k_nr using "andel_faktor_tob"
drop if _merge == 2
drop _merge

sort Lufthavn Kvt 

/* beregner antall og bruker faktor til å få kg per gruppe for 2023q1 og q2*/

* OBS OBS OBS
* Antall per varegruppe ved bruk av enhet_antall for AllTobakk.

gen antall = (1923 * andel) if new == 1 & Kvt == tq(2023q1) // OBS! antall for 2023q1
replace antall = (1060 * andel) if new == 1 & Kvt == tq(2023q2) // OBS! antall for 2023q2
gen kg_est = antall * faktor_sub if new == 1

/* Setter inn estimerte antall og kg for 2023q1 og 2023q2 før kollaps. */
replace kg = kg_est if new == 1
replace enhet_antall = antall if new == 1

drop andel faktor_sub antall kg_est

/* Ny k_nr siden den over er feil*/
drop k_nr
gen k_nr = quarter(dofq(Kvt))
label var k_nr "Kvartalsnummer (1–4)"


keep if Kvt == tq(2023q1) | Kvt == tq(2023q2)
keep if new == 1
keep Lufthavn Utsalg Varegruppe kg enhet_antall Kvt Gruppe antall_leveranse k_nr

save "Haugesund_est_tob", replace

restore 

********************************************************************************
** Appender estimater til hovedfil
*********************************************************************************


append using "Haugesund_est_tob"

list Lufthavn Gruppe kg enhet_antall Kvt antall_leveranse if Kvt == tq(2023q1) & Lufthavn == "Haugesund"

list Lufthavn Gruppe kg enhet_antall Kvt antall_leveranse if Kvt == tq(2023q2) & Lufthavn == "Haugesund"

drop if antall_leveranse == 1

collapse (sum) kg enhet_antall, by(Lufthavn Utsalg Gruppe Kvt)

drop if Gruppe == "AllTobakk"


********************************************************************************
/* Figur med omsetning av de ulike varegruppene for Haugesund per kvartal */
/*
** Haugesund
	twoway ///
	 (line kg Kvt, lpattern(solid) lcolor(blue)) ///
		if Lufthavn == "Haugesund", ///
		by(Gruppe, yrescale) ///
		title("Haugesund") ///
		xlabel(, angle(45)) 

** 
	twoway ///
	 (line kg Kvt, lpattern(solid) lcolor(blue)) ///
		if Lufthavn == "Kristiansand", ///
		by(Gruppe, yrescale) ///
		title("Kristiansand") ///
		xlabel(, angle(45)) 
*/

********************************************************************************

** Klargjør fila til kobling med TRN:
rename kg Antall
label var Antall "Antall i kg"
label var enhet_antall "Antall i enhet"
sort Lufthavn Utsalg Gruppe Kvt
order Lufthavn Utsalg Kvt Gruppe Antall


*******************************************************************************
** STEG 3: Visuell sjekk
*		Se på figurer av omsetning fra ARN-flyplasser
*		
*		Oppsummering: Ser ok ut
***************************************************************************
/
/* Varegruppe by flyplass */


* Sigaretter
	twoway ///
	 (line Antall Kvt if Utsalg=="Ankomst", lpattern(solid) lcolor(blue)) ///
		(line Antall Kvt if Utsalg=="Avgang", lpattern(solid) lcolor(red)) ///
		(line Antall Kvt if Utsalg=="Total", lpattern(solid) lcolor(green)) ///
		if Gruppe == "Sigaretter", ///
		by(Lufthavn, yrescale) ///
		title("Sigaretter") ///
		xlabel(, angle(45)) ///
		legend(order(1 "Ankomst - Antall" 2 "Avgang - Antall" 3 "Total - Antall"))

	
	* Snus
	twoway ///
	 (line Antall Kvt if Utsalg=="Ankomst", lpattern(solid) lcolor(blue)) ///
		(line Antall Kvt if Utsalg=="Avgang", lpattern(solid) lcolor(red)) ///
		(line Antall Kvt if Utsalg=="Total", lpattern(solid) lcolor(green)) ///
		if Gruppe == "Snus", ///
		by(Lufthavn, yrescale) ///
		title("Snus") ///
		xlabel(, angle(45)) ///
		legend(order(1 "Ankomst - Antall" 2 "Avgang - Antall" 3 "Total - Antall"))	
	
	
	* Tobakk
	twoway ///
	 (line Antall Kvt if Utsalg=="Ankomst", lpattern(solid) lcolor(blue)) ///
		(line Antall Kvt if Utsalg=="Avgang", lpattern(solid) lcolor(red)) ///
		(line Antall Kvt if Utsalg=="Total", lpattern(solid) lcolor(green)) ///
		if Gruppe == "Tobakk", ///
		by(Lufthavn, yrescale) ///
		yscale(range(0 .)) ///
		title("Tobakk") ///
		xlabel(, angle(45)) ///
		legend(order(1 "Ankomst - Antall" 2 "Avgang - Antall" 3 "Total - Antall"))	


	* Sigarer
	twoway ///
	 (line Antall Kvt if Utsalg=="Ankomst", lpattern(solid) lcolor(blue)) ///
		(line Antall Kvt if Utsalg=="Avgang", lpattern(solid) lcolor(red)) ///
		(line Antall Kvt if Utsalg=="Total", lpattern(solid) lcolor(green)) ///
		if Gruppe == "Sigarer", ///
		by(Lufthavn, yrescale) ///
		title("Sigarer") ///
		xlabel(, angle(45)) ///
		legend(order(1 "Ankomst - Antall" 2 "Avgang - Antall" 3 "Total - Antall"))	


drop enhet_antall

sort Lufthavn Utsalg Gruppe Kvt
save "ARN_2023-2025_tob.dta", replace

** Fila er klar for å kobles med TRN.

** Filen slutter her. 


