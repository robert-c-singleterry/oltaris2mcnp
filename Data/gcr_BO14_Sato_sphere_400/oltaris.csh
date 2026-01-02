#!/bin/csh
#
set bc    = "gcr_BO14_Sato_sphere_400"
set pts   = "200"
set minCE = "1.0e-2"
set minSE = "1.0e+0"
set maxSE = "1.0e6"
set mod   = "Y"
set iso   = ""
set ana   = ""
set bias  = "1/E"
set geo   = "sphere"
set met   = "400"
#
ln -s "Data/${bc}/boundary_flux_vs_energy_vs_isotope.txt" oltaris.dat
#
fpm run --target oltaris2mcnp  --  "${pts}" "${minCE}" "${minSE}" "${maxSE}" "${mod}" "${iso}" "${ana}" "${bias}" "${geo}" "${met}"
#
rm oltaris.dat
#
exit
