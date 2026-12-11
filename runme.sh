#!/bin/bash
set -euo pipefail

GRIDDIMENSION=128   # default for nx, ny and nz
NX="128"
NY="128"
NZ="128"
DROP_MULT=100
PP_NODES=1
TIMAX=200.0

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"

usage() {
    cat <<EOF
Usage: $(basename "$0") [OPTIONS]

Build CM1 (if bin/cm1.exe doesn't exist yet) and submit it to HTCondor.
Each generated namelist.input gets its own directory
  run/YYYY-MM-DD_HH-MM-SS/<cores>c
holding cm1.exe, namelist.input (filled in from run/namelist.tmpl), 
params.txt.

Options:
  -t, --time_max VALUE        Max simulation time, fills @TIMAX         (default: ${TIMAX})
  -g, --grid_dimension VALUE  Sets nx, ny and nz together              (default: ${GRIDDIMENSION})
      --nx VALUE              Grid x size, fills @NX (overrides -g)
      --ny VALUE              Grid y size, fills @NY (overrides -g)
      --nz VALUE              Grid z size, fills @NZ (overrides -g)
  -p, --ppnodes VALUE         Post-processing nodes, fills @PP_NODES    (default: ${PP_NODES})
  -d, --dropmult VALUE        Droplet multiplier, fills @DMULT_VAR      (default: ${DROP_MULT})
  -h, --help                  Show this help message and exit

Examples:
  $(basename "$0") -g 256 -d 50 -t 3600.0
  $(basename "$0") -g 256 --nz 64          # 256 x 256 x 64 grid
EOF
}

if [ $# -eq 0 ]; then
    echo "No args were given..."
    usage
    exit 0
fi

# Save the exact command line before the argument loop shifts it away
CMDLINE="$0 $*"

while [[ $# -gt 0 ]]; do
    case $1 in
        -h|--help)
            usage
            exit 0
            ;;
        -t|--time_max)
            TIMAX="$2"
            shift 2
            ;;
        -g|--grid_dimension)
            GRIDDIMENSION="$2"
            shift 2
            ;;
        --nx)
            NX="$2"
            shift 2
            ;;
        --ny)
            NY="$2"
            shift 2
            ;;
        --nz)
            NZ="$2"
            shift 2
            ;;
        -p|--ppnodes)
            PP_NODES="$2"
            shift 2
            ;;
        -d|--dropmult)
            DROP_MULT="$2"
            shift 2
            ;;
        -*)
            echo "Invalid option: $1" >&2
            usage >&2
            exit 255
            ;;
        *)
            echo "Unexpected argument: $1" >&2
            usage >&2
            exit 255
            ;;
    esac
done

# --nx/--ny/--nz win over -g, whatever order they were given in
NX="${NX:-$GRIDDIMENSION}"
NY="${NY:-$GRIDDIMENSION}"
NZ="${NZ:-$GRIDDIMENSION}"

module purge
module load intelmpi
module load cuda
module load intel
module load netcdf

# build the executable
if ! [ -f "run/cm1.exe" ]; then
    mkdir -p bin
    make -C ./src clean
    make -C ./src -j 8 FC=mpiifx USE_MPI=true USE_NETCDF=true
fi

START_DIR="$PWD"
TIMESTAMP="$(date +%Y-%m-%d_%H-%M-%S)"
dirname="${TIMESTAMP}"

mkdir -p run
mkdir "run/${dirname}"

cp run/cm1.exe "run/${dirname}"
cp run/onefile.F "run/${dirname}"
cp namelist.tmpl "run/${dirname}"
cd "run/${dirname}"

sed "s/@DROP_MULT/${DROP_MULT}/g" ./namelist.tmpl > namelist.input.a
sed "s/@PP_NODES/${PP_NODES}/g" ./namelist.input.a > namelist.input.b
sed "s/@TIMAX/${TIMAX}/g" ./namelist.input.b > namelist.input.c
sed "s/@GRIDDIMENSION/${GRIDDIMENSION}/g" ./namelist.input.c > namelist.input.d
sed "s/@NX/${NX}/g" ./namelist.input.c > namelist.input.d
sed "s/@NY/${NY}/g" ./namelist.input.d > namelist.input.e
sed "s/@NZ/${NZ}/g" ./namelist.input.e > namelist.input
rm namelist.input.a namelist.input.b namelist.input.c namelist.input.d namelist.input.e

cat > params.txt <<EOF
Run started:      $(date '+%Y-%m-%d %H:%M:%S %Z')
Command:          ${CMDLINE}
Host:             $(hostname)

TIMAX:             ${TIMAX}
GRIDDIMENSION (x): ${NX}
GRIDDIMENSION (y): ${NY}
GRIDDIMENSION (z): ${NZ}
PP_NODES:          ${PP_NODES}
DROP_MULT:         ${DROP_MULT}
EOF

mpirun -n ${PP_NODES} ./cm1.exe
