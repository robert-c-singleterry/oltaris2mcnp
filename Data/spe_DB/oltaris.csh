#!/bin/csh
#
set bc    = "spe_DB"
set pts   = "200"
set minCE = "10.0"
set minSE = "10.0"
set maxSE = "1.0e4"
set mod   = "Y"
set iso   = ""
set ana   = ""
set bias  = "1/E"
set geo   = "slab"
set met   = "100"
#
ln -s "Data/${bc}/boundary_fluence_vs_energy_vs_isotope.txt" oltaris.dat
#
fpm run --target oltaris2mcnp  --  "${pts}" "${minCE}" "${minSE}" "${maxSE}" "${mod}" "${iso}" "${ana}" "${bias}" "${geo}" "${met}"
#
rm oltaris.dat
#
exit
