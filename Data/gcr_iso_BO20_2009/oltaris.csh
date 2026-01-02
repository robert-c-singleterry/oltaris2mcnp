#!/bin/csh
#
set bc    = "gcr_iso_BO20_2009"
set pts   = "200"
set minCE = "1.0e-3"
set minSE = "1.0e-3"
set maxSE = "1.0e6"
set mod   = ""
set iso   = ""
set ana   = ""
set bias  = "1/E"
set geo   = "slab"
set met   = "100"
#
ln -s "Data/${bc}/boundary_flux_vs_energy_vs_isotope.txt" oltaris.dat
#
fpm run --target oltaris2mcnp  --  "${pts}" "${minCE}" "${minSE}" "${maxSE}" "${mod}" "${iso}" "${ana}" "${bias}" "${geo}" "${met}"
#
rm oltaris.dat
#
exit
