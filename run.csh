#!/bin/csh
#
if ( -d Output ) then
    rm -rf Output
endif
mkdir Output
#
foreach direct ( `ls -1 Data` )
    echo "**********  Executing example for ${direct}  **********"
    echo
    source Data/${direct}/oltaris.csh >& out.log
    mkdir Output/${direct}
    mv MCNP*     Output/${direct}
    mv *OLTARIS* Output/${direct}
    mv *.mcnp    Output/${direct}
    mv out.log   Output/${direct}
    foreach file ( `ls -1 Output/${direct}` )
	if ( ${file} == "out.log" ) then
	    echo "Difference for ${file}  --  ignore any FPM output"
	else
	    echo "Difference for ${file}"
	endif
	diff -iEbwBy --width=164 --strip-trailing-cr --suppress-common-lines Output/${direct}/${file} Out/${direct}/${file}
	echo "End Difference for ${file}"
	echo
    end
end
#
echo "Removing the Output directory"
if ( -d Output ) then
    rm -rf Output
endif
#
