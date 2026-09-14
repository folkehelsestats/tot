*******************************************************************************
*	Fil opprettet/oppdatert 2026 - omhandler Tobakk
*	Kobler taxfree-omsetning fra ARN og TRN til én komplett fil.
*		- Sluttfil heter nå Tax-Free 2025_tob.dta
*	Filen er opprettet av Bente Øvrebø, Hdir.
*******************************************************************************

clear all

cd "O:\Prosjekt\Rusdata\Omsetning\Taxfree_originalfiler\"


********************************************************************************
** DEL 1: Les inn og kombiner rådata fra alle ARN og TRN
********************************************************************************

use "Airport Retail Norway\ARN_2023-2025_tob.dta", clear
append using "Travel Retail Norway\TRN 2023-2025_tob.dta"
compress

/* Fjern trailing blanks */
replace Utsalg = rtrim(Utsalg)


********************************************************************************
** DEL 2: Sikre at alle lufthavner og varegrupper finnes i alle kvartal
********************************************************************************

sort Lufthavn
by Lufthavn: tab Kvt
by Lufthavn: tab Kvt Gruppe

tab Utsalg, mi // sjekk missing


/* Legg til totalomsetning der den mangler */
reshape wide Antall, i(Kvt Lufthavn Gruppe) j(Utsalg) string
replace AntallTotal = AntallAnkomst + AntallAvgang ///
	if (AntallTotal == .) & (AntallAnkomst != .) & (AntallAvgang != .)

/* Sikre at alle lufthavner har samme varegrupper */
reshape wide Antall*, i(Kvt Gruppe) j(Lufthavn) string
drop if Gruppe == ""
reshape long

/* Sjekker om noen har missing i alle varegrupper - bør ikke ha det på total*/
list Lufthavn Kvt Gruppe if AntallTotal == .

replace AntallTotal = 0 if Lufthavn == "Kristiansund" & Kvt == tq(2023q1)
replace AntallTotal = 0 if Lufthavn == "Kristiansund" & Kvt == tq(2023q4)
replace AntallTotal = 0 if Lufthavn == "Kristiansund" & Kvt == tq(2024q1)


replace AntallAnkomst = 0 if AntallTotal == 0
replace AntallAvgang = 0 if AntallTotal == 0

/* Sanity check*/
list Lufthavn Kvt Gruppe if AntallTotal == .
 


reshape long Antall, i(Kvt Lufthavn Gruppe) j(Utsalg) string



/* Omsetning under 0*/
list Kvt Lufthavn Gruppe Utsalg Antall if Antall <0
list Antall Gruppe Utsalg if Lufthavn == "Ålesund" & Kvt == tq(2023q2)

	/* OBS! Endrer negativ verdi til 0 */
replace Antall = 0 if Kvt == tq(2023q2) & Lufthavn == "Ålesund" & Utsalg == "Ankomst" & Gruppe == "Sigarer"


********************************************************************************
** Figurer for visuell sjekk av alle flyplassene sammen etter varegruppe:
********************************************************************************

/* Figurer etter varegruppe */
/*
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
		yscale(range(0 .)) ///
		title("Snus") ///
		xlabel(, angle(45)) ///
		legend(order(1 "Ankomst - Antall" 2 "Avgang - Antall" 3 "Total - Antall"))	

/*	* NikotinfriSnus
	twoway ///
	 (line Antall Kvt if Utsalg=="Ankomst", lpattern(solid) lcolor(blue)) ///
		(line Antall Kvt if Utsalg=="Avgang", lpattern(solid) lcolor(red)) ///
		(line Antall Kvt if Utsalg=="Total", lpattern(solid) lcolor(green)) ///
		if Gruppe == "NikotinfriSnus", ///
		by(Lufthavn, yrescale) ///
		yscale(range(0 .)) ///
		title("NikotinfriSnus") ///
		xlabel(, angle(45)) ///
		legend(order(1 "Ankomst - Antall" 2 "Avgang - Antall" 3 "Total - Antall"))	
*/
	* Tobakk
	twoway ///
	 (line Antall Kvt if Utsalg=="Ankomst", lpattern(solid) lcolor(blue)) ///
		(line Antall Kvt if Utsalg=="Avgang", lpattern(solid) lcolor(red)) ///
		(line Antall Kvt if Utsalg=="Total", lpattern(solid) lcolor(green)) ///
		if Gruppe == "Tobakk", ///
		by(Lufthavn, yrescale) ///
		title("Tobakk") ///
		xlabel(, angle(45)) ///
		legend(order(1 "Ankomst - Antall" 2 "Avgang - Antall" 3 "Total - Antall"))	
*/



********************************************************************************
** DEL 3: Ved mangel på totalomsetning for noen flyplasser:
** Lag balansert panel
********************************************************************************
/* Sjekk missing på total*/
list Lufthavn Kvt Gruppe if Utsalg == "Total" & Antall == .


reshape wide Antall, i(Kvt Lufthavn Utsalg) j(Gruppe) string
reshape wide Antall*, i(Kvt Lufthavn) j(Utsalg) string
egen id = group(Lufthavn), label lname(Lufthavn)
xtset id Kvt, quarterly
tsfill, full
drop Lufthavn
decode id, gen(Lufthavn)
label var Lufthavn "Lufthavn"
drop id

reshape long
reshape long Antall, i(Kvt Lufthavn Utsalg) j(Gruppe) string
label var Gruppe "Gruppe"

/* Eksporterer dette til kobling fremover
export delimited using O:\Prosjekt\Rusdata\Omsetning\Taxfree_originalfiler\tob_2023-2025.csv, replace 
*/



********************************************************************************
** DEL 4: Legger til utenlandspassasjerer 
** Estimer totalomsetning etter liter per utenlandspassasjer. 
********************************************************************************
********************************************************************************
/* Legger til Passasjerdata som inkluderer andel ankomst*/
reshape wide Antall, i(Kvt Lufthavn Gruppe) j(Utsalg) string

merge m:1 Kvt Lufthavn using "Passasjerer\Passasjerer SSB 2023-2025.dta"
drop if _merge != 3
drop _merge

reshape long Antall SSB, i(Kvt Lufthavn Gruppe) j(Utsalg) string

rename SSB Utland
label var Utland "Passasjerer"

/* Null utlandspassasjerer = 0 taxfreeomsetning*/
replace Antall = 0 if Utland == 0


reshape wide Antall Utland, i(Kvt Lufthavn Gruppe) j(Utsalg) string


*******************************************************************************
*******************************************************************************

/* Ser på figurer for antall liter per utenlandspassasjer for å se etter feil*/

*******************************************************************************
*******************************************************************************
/*

reshape long

gen AntPas = (Antall/Utland)*1000 // antall gram per passasjer

sort Lufthavn Utsalg Gruppe Kvt 


* Sigaretter:
	 * Antall g per utlandspassasjer  
	 twoway (line AntPas Kvt if Utsalg=="Ankomst", sort cmissing(n)) ///
       (line AntPas Kvt if Utsalg=="Avgang", sort cmissing(n)) ///
       (line AntPas Kvt if Utsalg=="Total", sort cmissing(n)) ///
       if Gruppe=="Sigaretter", ///
       ylabel(#2) ///
       by(Lufthavn, yrescale note("")) ///
	   title("Sigaretter -g per pas") ///
	   legend(order(1 "Ankomst" 2 "Avgang" 3 "Total")) ///
		xlabel(, angle(45)) 
	* Antall
  twoway (line Antall Kvt if Utsalg=="Ankomst", sort cmissing(n)) ///
       (line Antall Kvt if Utsalg=="Avgang", sort cmissing(n)) ///
       (line Antall Kvt if Utsalg=="Total", sort cmissing(n)) ///
       if Gruppe=="Sigaretter", ///
       ylabel(#2) ///
       by(Lufthavn, yrescale note("")) ///
	   title("Sigaretter - kg") ///
	   legend(order(1 "Ankomst" 2 "Avgang" 3 "Total")) ///
		xlabel(, angle(45)) 
	   
* Sigarer
	* Antall g per utlandspassasjer  
	 twoway (line AntPas Kvt if Utsalg=="Ankomst", sort cmissing(n)) ///
       (line AntPas Kvt if Utsalg=="Avgang", sort cmissing(n)) ///
       (line AntPas Kvt if Utsalg=="Total", sort cmissing(n)) ///
       if Gruppe=="Sigarer", ///
       ylabel(#2) ///
       by(Lufthavn, yrescale note("")) ///
	   title("Sigarer -g per pas") ///
	   legend(order(1 "Ankomst" 2 "Avgang" 3 "Total")) ///
		xlabel(, angle(45)) 
	* Antall
  twoway (line Antall Kvt if Utsalg=="Ankomst", sort cmissing(n)) ///
       (line Antall Kvt if Utsalg=="Avgang", sort cmissing(n)) ///
       (line Antall Kvt if Utsalg=="Total", sort cmissing(n)) ///
       if Gruppe=="Sigarer", ///
       ylabel(#2) ///
       by(Lufthavn, yrescale note("")) ///
	   title("Sigarer - kg") ///
	   legend(order(1 "Ankomst" 2 "Avgang" 3 "Total")) ///
		xlabel(, angle(45)) 
	   
* Snus  
	* Antall l per utlandspassasjer  
	 twoway (line AntPas Kvt if Utsalg=="Ankomst", sort cmissing(n)) ///
       (line AntPas Kvt if Utsalg=="Avgang", sort cmissing(n)) ///
       (line AntPas Kvt if Utsalg=="Total", sort cmissing(n)) ///
       if Gruppe=="Snus", ///
       ylabel(#2) ///
       by(Lufthavn, yrescale note("")) ///
	   title("Snus -g per pas") ///
	   legend(order(1 "Ankomst" 2 "Avgang" 3 "Total")) ///
		xlabel(, angle(45)) 
	* Antall
  twoway (line Antall Kvt if Utsalg=="Ankomst", sort cmissing(n)) ///
       (line Antall Kvt if Utsalg=="Avgang", sort cmissing(n)) ///
       (line Antall Kvt if Utsalg=="Total", sort cmissing(n)) ///
       if Gruppe=="Snus", ///
       ylabel(#2) ///
       by(Lufthavn, yrescale note("")) ///
	   title("Snus - kg") ///
	   legend(order(1 "Ankomst" 2 "Avgang" 3 "Total")) ///
		xlabel(, angle(45)) 

* Tobakk   
	* Antall g per utlandspassasjer  
	 twoway (line AntPas Kvt if Utsalg=="Ankomst", sort cmissing(n)) ///
       (line AntPas Kvt if Utsalg=="Avgang", sort cmissing(n)) ///
       (line AntPas Kvt if Utsalg=="Total", sort cmissing(n)) ///
       if Gruppe=="Tobakk", ///
       ylabel(#2) ///
       by(Lufthavn, yrescale note("")) ///
	   title("Tobakk -g per pas") ///
	   legend(order(1 "Ankomst" 2 "Avgang" 3 "Total")) ///
		xlabel(, angle(45)) 
	* Antall
  twoway (line Antall Kvt if Utsalg=="Ankomst", sort cmissing(n)) ///
       (line Antall Kvt if Utsalg=="Avgang", sort cmissing(n)) ///
       (line Antall Kvt if Utsalg=="Total", sort cmissing(n)) ///
       if Gruppe=="Tobakk", ///
       ylabel(#2) ///
       by(Lufthavn, yrescale note("")) ///
	   title("Tobakk - kg") ///
	   legend(order(1 "Ankomst" 2 "Avgang" 3 "Total")) ///
		xlabel(, angle(45)) 
		

drop AntPas
reshape wide


*******************************************************************************
** Dersom det er noen tydelige feil i Antall / AntPas som synes fra grafene, 
** må de erstattes til missing for de Kvt, flyplassene og gruppene det gjelder.
*******************************************************************************
*/

********************************************************************************
** DEL 5: Estimerer ANKOMST og AVGANG for flyplasser som ikke har dette
** I do-fil 4a er det testet ut ulike metoder for å estimere anomst_avgang
** Her brukes den valgte metoden: m2b
********************************************************************************
********************************************************************************




*------- 0. Datapreparering -------*

* Numeriske variabler:
encode Lufthavn, gen(airport)
encode Gruppe,   gen(grp)
gen kvt = quarter(dofq(Kvt)) 

replace AntallAvgang = 0 if AntallTotal == 0

* Utfallsvariabel: ankomstandel av total omsetning 
gen andel_ank = AntallAnkomst/AntallTotal 
replace andel_ank = 0 if AntallAnkomst == 0 | AntallTotal == 0

* Forklaringsvariabel: ankomstandel av passasjerene
gen pax_andel_ank = UtlandAnkomst/UtlandTotal
replace pax_andel_ank = 0 if UtlandAnkomst == 0 | UtlandTotal == 0


*=============================================================*
* Endelig prediksjon med metode m2b - samme som for alkohol   *
* fracreg logit med gruppe + kvartal + passasjerandel         *
*=============================================================*



********************************************************************************
** M2b på fullt datasett — inkludert observasjoner som mangler andel_ank
**
** Modellen estimeres på rader der andel_ank er kjent (ikke missing).
** Prediksjonen kjøres på alle rader, også de som mangler andel_ank.
********************************************************************************


/* Predikere antall ankomst-andel */
fracreg logit andel_ank i.grp i.kvt pax_andel_ank ///
    if andel_ank != ., vce(robust)
	

predict sh_pred

* Sanity check


/* Gjennomsnitt bør matche og min ikke under 0, maks ikke over 1*/
tabstat andel_ank sh_pred if andel_ank !=.,  stat(mean sd min max) by(grp)
*tabstat andel_ank sh_pred, stat(mean sd min max) by(grp)


/* Korrelasjonsplot per gruppe */
	/* Se etter hvor tett den ligger på 45-graderslinja*/
twoway (scatter andel_ank sh_pred) ///
       (function y=x, range(0 1) lcolor(gs8) lpattern(dash)), ///
    by(grp, yrescale) ///
    title("Faktisk vs. predikert andel") ///
    xtitle("Predikert") ytitle("Faktisk")
	

* Lager predikerte verdier der vi mangler observasjoner
gen AntallAnkomst_final = sh_pred * AntallTotal
gen AntallAvgang_final = AntallTotal - AntallAnkomst_final

* Erstatt med faktiske verdier der vi har observasjoner
replace AntallAnkomst_final = AntallAnkomst if andel_ank !=.
replace AntallAvgang_final = AntallAvgang if andel_ank !=.

label var AntallAnkomst_final "Kg ankomst (inkl. estimert v/ fracreg)"
label var AntallAvgang_final  "Kg avgang (inkl. estimert v/ fracreg)"

*--- Konsistenssjekk: ankomst + avgang = total ---*
gen diff = (abs(AntallAnkomst_final + AntallAvgang_final) - AntallTotal)

* Sanity check
list Kvt Lufthavn Gruppe AntallAnkomst AntallAvgang if diff == .
list Kvt Lufthavn Gruppe AntallAnkomst AntallAvgang if diff >= 0.5
list Kvt Lufthavn Gruppe AntallAnkomst AntallAvgang if diff <= -0.5

di _n "=== Konsistenssjekk: differanse mellom (ank+avg) og total ==="
sum diff
list Lufthavn Kvt Gruppe AntallTotal AntallAnkomst_final AntallAvgang_final ///
    diff if diff > 0.001
	* Viser de flyplassene og kvartalene med sig avvik. 
	* Differansen som kommer opp er pga at det var minus som ble endret over.
	
*--- Sjekk for missing i prediksjonene ---*
di _n "=== Sjekk for missing i endelige tall ==="
count if missing(AntallAnkomst_final) & andel_ank ==.
count if missing(AntallAvgang_final)  & andel_ank ==.


* Treningsutvalg (flyplasser med komplett ankomst/avgang-data)
gen byte training = inlist(Lufthavn, "Oslo", "Bergen", "Stavanger", ///
    "Trondheim", "Molde", "Torp", "Ålesund")
	
	
*--- Oversikt over predikert ankomstandel per testflyplass og gruppe ---*
di _n "=== Predikert ankomstandel per testflyplass ==="
table Gruppe Lufthavn if training==0, stat(mean sh_pred) // predikert andel
di _n "=== Ankomstandel per flyplass med dette ==="
table Gruppe Lufthavn if training==1, stat(mean andel_ank) // faktisk observert andel


*--- Rimelighetssjekk: ligger andelen i et fornuftig intervall? ---*
di _n "=== Range for predikert andel (testflyplasser) ==="
sum sh_pred if training==0, detail


drop sh_pred






********************************************************************************
*---- LAGER FIGURER -------*
********************************************************************************
*--- Lag tidsserievariabel hvis du ikke har den ---*

** Alle flyplsser i en figur:
* Snus
  twoway (line AntallAnkomst_final Kvt, sort cmissing(n)) ///
       (line AntallAvgang_final Kvt, sort cmissing(n)) ///
       (line AntallTotal Kvt, sort cmissing(n)) ///
       if Gruppe=="Snus", ///
       ylabel(#2) ///
       by(Lufthavn, yrescale note("")) ///
	   title("Snus - Est_kg") ///
	   legend(order(1 "Ankomst" 2 "Avgang" 3 "Total")) ///
		xlabel(, angle(45)) 

* Sigaretter
  twoway (line AntallAnkomst_final Kvt, sort cmissing(n)) ///
       (line AntallAvgang_final Kvt, sort cmissing(n)) ///
       (line AntallTotal Kvt, sort cmissing(n)) ///
       if Gruppe=="Sigaretter", ///
       ylabel(#2) ///
       by(Lufthavn, yrescale note("")) ///
	   title("Sigaretter - Est_kg") ///
	   legend(order(1 "Ankomst" 2 "Avgang" 3 "Total")) ///
		xlabel(, angle(45)) 

* Sigarer
  twoway (line AntallAnkomst_final Kvt, sort cmissing(n)) ///
       (line AntallAvgang_final Kvt, sort cmissing(n)) ///
       (line AntallTotal Kvt, sort cmissing(n)) ///
       if Gruppe=="Sigarer", ///
       ylabel(#2) ///
       by(Lufthavn, yrescale note("")) ///
	   title("Sigarer - Est_kg") ///
	   legend(order(1 "Ankomst" 2 "Avgang" 3 "Total")) ///
		xlabel(, angle(45)) 
		
* Tobakk
  twoway (line AntallAnkomst_final Kvt, sort cmissing(n)) ///
       (line AntallAvgang_final Kvt, sort cmissing(n)) ///
       (line AntallTotal Kvt, sort cmissing(n)) ///
       if Gruppe=="Tobakk", ///
       ylabel(#2) ///
       by(Lufthavn, yrescale note("")) ///
	   title("Tobakk - Est_kg") ///
	   legend(order(1 "Ankomst" 2 "Avgang" 3 "Total")) ///
		xlabel(, angle(45)) 



** Ferdigstiller fila:

replace AntallAnkomst = AntallAnkomst_final if AntallAnkomst ==.
replace AntallAvgang = AntallAvgang_final if AntallAvgang ==.

drop airport- training


reshape long Antall Utland, i(Kvt Lufthavn Gruppe) j(Utsalg) string
sort Kvt Lufthavn 

/* Trenger ikke passasjertallene videre*/
drop Utland

cd "O:\Prosjekt\Rusdata\Omsetning\Taxfree_originalfiler\"
save "Tax-Free 2023-2025_tob.dta", replace


**** Filen slutter her.
