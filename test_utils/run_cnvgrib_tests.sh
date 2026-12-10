#!/bin/sh
# This is a test script for the NCEPLIBS-grib_util project.
#
# Ed Hartnett, 12/25/21
# Alyson Stahl, 1/29/25

set -e
echo ""
echo "*** Running cnvgrib test"
if [ "${1:-}" = "--skip-png-index-baseline" ]; then
    echo "Skipping PNG index byte comparisons for Clang/Flang."
fi

# cnvgrib does not truncate existing output files.
check_png_roundtrip() {
    png_file=$1
    simple_file=$2

    ../utils/degrib2 "$png_file" > "$png_file.inventory"
    awk '
        /ERROR extracting field/ { failed = 1 }
        /DRS TEMPLATE 5\./ {
            if ($4 != 41) failed = 1
            count++
        }
        /Total Number of Fields Found =/ { total = $NF; reports++ }
        END {
            if (failed || reports != 1 || count == 0 || count != total) {
                print "Invalid PNG field inventory in " FILENAME > "/dev/stderr"
                exit 1
            }
        }
    ' "$png_file.inventory"

    grep 'DRS TEMPLATE 5\.' "$png_file.inventory" > "$png_file.drs"
    diff -w "$png_file.drs" data/ref_gdaswave.png_drs.txt

    rm -f "$png_file.simple.grib2"
    ../utils/cnvgrib -g22 -p0 "$png_file" "$png_file.simple.grib2"
    cmp "$png_file.simple.grib2" "$simple_file"
}

# Show all options
../utils/cnvgrib -h

# Run with zero arguments
../utils/cnvgrib && exit 2

# Run with incorrect number of arguments
../utils/cnvgrib -g21 data/ref_gdaswave.t00z.wcoast.0p16.f000.grib2 && exit 2

# Run with no -gxx option
../utils/cnvgrib -p0 data/ref_gdaswave.t00z.wcoast.0p16.f000.grib2 test_gdaswave.t00z.wcoast.0p16.f000.grib1 && exit 2

# Invalid master table version
../utils/cnvgrib -g21 -mastertable_ver_0 data/ref_gdaswave.t00z.wcoast.0p16.f000.grib2 test_gdaswave.t00z.wcoast.0p16.f000.grib1 && exit 2

# Invalid input file
../utils/cnvgrib -g21 - test_gdaswave.t00z.wcoast.0p16.f000.grib1 && exit 3

# Invalid conversion option
../utils/cnvgrib -g11 data/ref_gdaswave.t00z.wcoast.0p16.f000.grib2 test_gdaswave.t00z.wcoast.0p16.f000.grib1 && exit 5

# Convert test file to GRIB1.
../utils/cnvgrib -g21 data/ref_gdaswave.t00z.wcoast.0p16.f000.grib2 test_gdaswave.t00z.wcoast.0p16.f000.grib1

# Convert GRIB1 output back to GRIB2, create index, and compare to expected output
# First 120 bytes contain differences, so ignore them.

# Simple packing
rm -f test_gdaswave.t00z.wcoast.0p16.f000.g12_simple.grib2
../utils/cnvgrib -g12 -p0 test_gdaswave.t00z.wcoast.0p16.f000.grib1 test_gdaswave.t00z.wcoast.0p16.f000.g12_simple.grib2
../utils/grb2index 1 test_gdaswave.t00z.wcoast.0p16.f000.g12_simple.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g12_simple.grib2.idx
cmp -i 120 test_gdaswave.t00z.wcoast.0p16.f000.g12_simple.grib2.idx data/ref_gdaswave.t00z.wcoast.0p16.f000.g12_simple.grib2.idx

# Complex Packing
../utils/cnvgrib -g12 -p2 test_gdaswave.t00z.wcoast.0p16.f000.grib1 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex.grib2
../utils/grb2index 1 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex.grib2.idx
cmp -i 120 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex.grib2.idx data/ref_gdaswave.t00z.wcoast.0p16.f000.g12_complex.grib2.idx

# Complex Packing w/ primary missing values
../utils/cnvgrib -g12 -p2 -m test_gdaswave.t00z.wcoast.0p16.f000.grib1 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex_m.grib2
../utils/grb2index 1 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex_m.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex_m.grib2.idx
cmp -i 120 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex_m.grib2.idx data/ref_gdaswave.t00z.wcoast.0p16.f000.g12_complex_m.grib2.idx

# Complex Packing w/ no explicit missing values included
../utils/cnvgrib -g12 -p2 -m0 test_gdaswave.t00z.wcoast.0p16.f000.grib1 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex_m0.grib2
../utils/grb2index 1 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex_m0.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex_m0.grib2.idx
cmp -i 120 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex_m0.grib2.idx data/ref_gdaswave.t00z.wcoast.0p16.f000.g12_complex_m0.grib2.idx

# Complex Packing w/ 1st order diffs
../utils/cnvgrib -g12 -p31 test_gdaswave.t00z.wcoast.0p16.f000.grib1 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex1.grib2
../utils/grb2index 1 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex1.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex1.grib2.idx
cmp -i 120 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex1.grib2.idx data/ref_gdaswave.t00z.wcoast.0p16.f000.g12_complex1.grib2.idx

# Complex Packing w/ 2nd order diffs
../utils/cnvgrib -g12 -p32 test_gdaswave.t00z.wcoast.0p16.f000.grib1 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex2.grib2
../utils/grb2index 1 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex2.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex2.grib2.idx
cmp -i 120 test_gdaswave.t00z.wcoast.0p16.f000.g12_complex2.grib2.idx data/ref_gdaswave.t00z.wcoast.0p16.f000.g12_complex2.grib2.idx

# PNG Packing
rm -f test_gdaswave.t00z.wcoast.0p16.f000.g12_png.grib2
../utils/cnvgrib -g12 -p41 test_gdaswave.t00z.wcoast.0p16.f000.grib1 test_gdaswave.t00z.wcoast.0p16.f000.g12_png.grib2
../utils/grb2index 1 test_gdaswave.t00z.wcoast.0p16.f000.g12_png.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g12_png.grib2.idx
if [ "${1:-}" != "--skip-png-index-baseline" ]; then
    cmp -i 120 test_gdaswave.t00z.wcoast.0p16.f000.g12_png.grib2.idx data/ref_gdaswave.t00z.wcoast.0p16.f000.g12_png.grib2.idx
fi
check_png_roundtrip test_gdaswave.t00z.wcoast.0p16.f000.g12_png.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g12_simple.grib2

# Convert GRIB2 to GRIB2, create index, and compare to expected output
# First 120 bytes contain differences, so ignore them.

# Simple packing
rm -f test_gdaswave.t00z.wcoast.0p16.f000.g22_simple.grib2
../utils/cnvgrib -g22 -p0 data/ref_gdaswave.t00z.wcoast.0p16.f000.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g22_simple.grib2
../utils/grb2index 1 test_gdaswave.t00z.wcoast.0p16.f000.g22_simple.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g22_simple.grib2.idx
cmp -i 120 test_gdaswave.t00z.wcoast.0p16.f000.g22_simple.grib2.idx data/ref_gdaswave.t00z.wcoast.0p16.f000.g22_simple.grib2.idx

# Complex Packing
../utils/cnvgrib -g22 -p2 data/ref_gdaswave.t00z.wcoast.0p16.f000.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex.grib2
../utils/grb2index 1 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex.grib2.idx
cmp -i 120 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex.grib2.idx data/ref_gdaswave.t00z.wcoast.0p16.f000.g22_complex.grib2.idx

# Complex Packing w/ primary missing values
../utils/cnvgrib -g22 -p2 -m data/ref_gdaswave.t00z.wcoast.0p16.f000.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex_m.grib2
../utils/grb2index 1 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex_m.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex_m.grib2.idx
cmp -i 120 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex_m.grib2.idx data/ref_gdaswave.t00z.wcoast.0p16.f000.g22_complex_m.grib2.idx

# Complex Packing w/ no explicit missing values included
../utils/cnvgrib -g22 -p2 -m0 data/ref_gdaswave.t00z.wcoast.0p16.f000.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex_m0.grib2
../utils/grb2index 1 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex_m0.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex_m0.grib2.idx
cmp -i 120 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex_m0.grib2.idx data/ref_gdaswave.t00z.wcoast.0p16.f000.g22_complex_m0.grib2.idx

# Complex Packing w/ 1st order diffs
../utils/cnvgrib -g22 -p31 data/ref_gdaswave.t00z.wcoast.0p16.f000.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex1.grib2
../utils/grb2index 1 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex1.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex1.grib2.idx
cmp -i 120 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex1.grib2.idx data/ref_gdaswave.t00z.wcoast.0p16.f000.g22_complex1.grib2.idx

# Complex Packing w/ 2nd order diffs
../utils/cnvgrib -g22 -p32 data/ref_gdaswave.t00z.wcoast.0p16.f000.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex2.grib2
../utils/grb2index 1 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex2.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex2.grib2.idx
cmp -i 120 test_gdaswave.t00z.wcoast.0p16.f000.g22_complex2.grib2.idx data/ref_gdaswave.t00z.wcoast.0p16.f000.g22_complex2.grib2.idx

# PNG Packing
rm -f test_gdaswave.t00z.wcoast.0p16.f000.g22_png.grib2
../utils/cnvgrib -g22 -p41 data/ref_gdaswave.t00z.wcoast.0p16.f000.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g22_png.grib2
../utils/grb2index 1 test_gdaswave.t00z.wcoast.0p16.f000.g22_png.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g22_png.grib2.idx
if [ "${1:-}" != "--skip-png-index-baseline" ]; then
    cmp -i 120 test_gdaswave.t00z.wcoast.0p16.f000.g22_png.grib2.idx data/ref_gdaswave.t00z.wcoast.0p16.f000.g22_png.grib2.idx
fi
check_png_roundtrip test_gdaswave.t00z.wcoast.0p16.f000.g22_png.grib2 test_gdaswave.t00z.wcoast.0p16.f000.g22_simple.grib2

echo "*** SUCCESS!"
exit 0
