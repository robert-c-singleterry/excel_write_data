#!/bin/csh
#
echo "Running test"
fpm test >& out.log
foreach file ( `ls -1 Data` )
    echo "Differences for $file"
    diff -iEbwBy --width=164 --strip-trailing-cr --suppress-common-lines $file Data/$file
    echo "End Differences"
    rm $file
    echo
end
