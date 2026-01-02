#!/bin/csh
#
echo "Compiler Version:"
if ( ${FPM_FC} == "flang-new" ) then
    flang --version
else
    ${FPM_FC} --version
endif
echo
#
fpm build
#
