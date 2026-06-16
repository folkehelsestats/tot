*******************************************************************************
*	Fil opprettet/oppdatert 2025
*	Lager kvartalsvise rapporttabeller om taxfree-omsetning.
*	Oppdatert versjon av Rapport_Kvt.do
*	Endringer fra forrige versjon:
*		- Peker nå på Tax-Free 2025.dta (tidligere Tax-Free 2024.dta)
*		- Inkluderer data fra 2023, 2024 og 2025
*		- Befolkningstall over 15 år er lagt inn for 2023, 2024 og 2025
*	Filen er opprettet av Bente Øvrebø, Hdir.
*******************************************************************************
cd "O:\Prosjekt\Rusdata\Omsetning\"

********************************************************************************
** DEL 1: Hent inn taxfree-data og kollaps per kvartal
********************************************************************************

use "Taxfree_originalfiler\Tax-Free 2023-2025_tob.dta", clear

collapse (sum) Antall, by(Kvt Gruppe Utsalg) // trenger ikke Lufthavn lenger

reshape wide Antall, i(Gruppe Kvt) j(Utsalg) string
*reshape wide Antall* Utland*, i(Gruppe) j(Kvt) // kolonner for Antall og Utland etter ankomst, avgang og total (med Kvt)



********************************************************************************
/* ANKOMST og AVGANG tabell fra taxfree tobakk i tonn per år */
********************************************************************************
preserve 
gen År = year(dofq(Kvt))
collapse (sum) AntallAnkomst AntallAvgang AntallTotal, by(År Gruppe)

gen Ankomst = AntallAnkomst / 1000 // kg til tonn
gen Avgang = AntallAvgang / 1000
gen Total = AntallTotal / 1000

* Sanity check
gen sjekk = (Ankomst+Avgang)-Total
drop sjekk

drop Antall*

/* Få tallene i riktig oppsett*/
rename Ankomst v_Ankomst
rename Avgang  v_Avgang
rename Total   v_Total

reshape long v_, i(Gruppe År) j(Utsalg) string
reshape wide v_, i(År Utsalg) j(Gruppe) string

rename v_* *

order År Utsalg Snus Sigaretter Sigarer Tobakk


/* Exporter fil */
export excel using "O:\Prosjekt\Rusdata\Omsetning\Rapporter_mm_org\Til Tot\Taxfree ankomstomsetning 2023-2025_tob.xlsx", firstrow(variables) replace

restore
	
	
********************************************************************************
** Beregn gram per innbygger per år.
** Befolkning over 15 år (per kalenderår) 
********************************************************************************

gen År = year(dofq(Kvt))
collapse (sum) AntallAnkomst AntallAvgang AntallTotal, by(År Gruppe)

/* Må legge sammen vin og hetvin*/
reshape wide Antall*, i(År) j(Gruppe) string

reshape long


/* For å få gram per innbygger omsatt ved ankomst*/
gen Ankomst_gr = AntallAnkomst * 1000
gen Avgang_gr = AntallAvgang * 1000
gen Total_gr = AntallTotal * 1000

/* Droppe kg, så jeg kun har i gram*/
drop Antall*

/* Få tallene i riktig oppsett*/
rename Ankomst_gr v_Ankomst
rename Avgang_gr  v_Avgang
rename Total_gr   v_Total

reshape long v_, i(Gruppe År) j(Utsalg) string
reshape wide v_, i(År Utsalg) j(Gruppe) string

rename v_* *

/* Legger til antall innbyggere*/
gen over15aar = 4572917 // 2023
replace over15aar = 4639075 if År == 2024  
replace over15aar = 4691770 if År == 2025

/* gram per innbygger ved ankomst */
gen Sigarer_grover15 = Sigarer/over15aar
gen Sigaretter_grover15 = Sigaretter/over15aar
gen Snus_grover15 = Snus/over15aar
gen Tobakk_grover15 = Tobakk/over15aar

drop Sigarer Sigaretter Snus Tobakk over15aar

order År Utsalg Snus_grover15 Sigaretter_grover15 Sigarer_grover15 Tobakk_grover15

/* Exporter fil */
export excel using "O:\Prosjekt\Rusdata\Omsetning\Rapporter_mm_org\Til Tot\Taxfree ankomstomsetning per innbygger 2023-2025_tob.xlsx", firstrow(variables) replace




**** Filen slutter her.