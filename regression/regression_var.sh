#!/bin/sh
# It is now possible to run all regression tests (except RTMA) using the hybrid ensemble option with
# internally generated random ensemble perturbations.  No script changes are required.
#  To run with hybrid ensemble option on, change HYBENS_GLOBAL and/or HYBENS_REGIONAL from "false" to "true".
#  These are located at the end of this script.

if [ "$#" = 7 ] ; then
  export basedir=$1
  export builddir=$2
  export gsisrc=$3
  export gsiexec_updat=$4
  export enkfexec_updat=$5
  export gsiexec_contrl=$6
  export enkfexec_contrl=$7
  export fixgsi="$gsisrc/fix"
  export scripts="$gsisrc/regression"
  export modulefiles="$gsisrc/modulefiles"
  export ush="$gsisrc/ush"
  export cmaketest="true"
  export clean="false"
  dir_root="${builddir%/*}"
  export ptmpName="${dir_root##*/}"
else
  # Name of the branch being tested
  updat="XXXXXXXX"
  contrl="XXXXXXXX"
  export cmaketest="false"
  export clean="false"
  export ptmpName=""
fi

# Determine the machine
if [[ -d /scratch3 ]]; then # Hera or Ursa
  mount=$(findmnt -n -o SOURCE /home)
  if [[ ${mount} =~ "ursa" ]]; then
    export machine="Ursa"
  else
    export machine="Hera"
  fi
elif [[ -d /gpfs/f6 ]]; then # GaeaC6
  export machine="gaeac6"
elif [[ -d /lfs-c1a || -d /lfs-c1b ]]; then # nimbus (/lfs is now the shared dynamic tier, not a per-zone filesystem)
  export machine="nimbus"
elif [[ -d /work ]]; then # Orion or Hercules
  mount=$(findmnt -n -o SOURCE /home)
  if [[ ${mount} =~ "hercules" ]]; then
    export machine="Hercules"
  else
    export machine="Orion"
  fi
elif [[ -d /lfs/h2 ]]; then # wcoss2 or acorn
  if [[ $(hostname -f) =~ "alogin" ]]; then
    export machine="acorn"
  else
    export machine="wcoss2"
  fi
elif [[ ! -z "${PW_CSP:+x}" ]]; then # noaacloud
   case "${PW_CSP}" in
      "aws" | "google" | "azure")
        export machine="noaacloud"
        ;;
   esac
fi
echo "Running Regression Tests on '$machine'";

case $machine in
  gaeac6)
    export queue="normal"
    export group="ira-sti"
    export noscrub="/gpfs/f6/${group}/scratch/${USER}/${LOGNAME}/gsi_tmp/noscrub"
    export ptmp="/gpfs/f6/${group}/scratch/${USER}/${LOGNAME}/gsi_tmp/ptmp"
    export casesdir="/gpfs/f6/ira-sti/world-shared/Russ.Treadon/CASES/regtest"

    export check_resource="no"
    export accnt="ira-sti"
  ;;
  wcoss2 | acorn)
      export local_or_default="${local_or_default:-/lfs/h2/emc/da/noscrub/$LOGNAME}"
      if [ -d $local_or_default ]; then
          export noscrub="$local_or_default/noscrub"
      elif [ -d /lfs/h2/emc/global/noscrub/$LOGNAME ]; then
          export noscrub="/lfs/h2/emc/global/noscrub/$LOGNAME/noscrub"
      fi

      export queue="${queue:-dev}"
      export group="${group:-global}"
      if [[ "$cmaketest" = "false" ]]; then
	  export basedir="/lfs/h2/emc/da/noscrub/$LOGNAME/gsi"
      fi
      export ptmp="${ptmp:-/lfs/h2/emc/ptmp/$LOGNAME/$ptmpName}"

      export casesdir="/lfs/h2/emc/global/noscrub/russ.treadon/CASES/regtest"

      export check_resource="no"
      export accnt="${accnt:-GFS-DEV}"
  ;;
  nimbus)
      # Nimbus has two independent filesets, /lfs-c1a and /lfs-c1b.  Jobs running
      # on c1a compute nodes cannot see c1b paths (and vice versa), so everything
      # must come from the fileset the tests are invoked from.
      # (/lfs/... is the shared dynamic tier and must never be used here.)
      nimbus_fs_from_path() {
          local p
          p=$(readlink -f "$1" 2>/dev/null) || p="$1"
          if [[ "$p" =~ ^/lfs-(c1[ab])(/|$) ]]; then
              echo "${BASH_REMATCH[1]}"
          fi
      }

      # Fileset selection order (same idea as modulefiles/gsi_nimbus.oneapi.lua):
      #   1. NIMBUS_FILESET environment variable (c1a or c1b)
      #   2. real path of the GSI source tree / build tree (ctest mode)
      #   3. real path of this script
      #   4. current working directory
      nimbus_fileset="${NIMBUS_FILESET:-}"
      if [[ -z "$nimbus_fileset" ]]; then
          for nimbus_p in "${gsisrc:-}" "${builddir:-}" "${BASH_SOURCE[0]:-}" "$PWD"; do
              [[ -n "$nimbus_p" ]] || continue
              nimbus_fileset=$(nimbus_fs_from_path "$nimbus_p")
              [[ -n "$nimbus_fileset" ]] && break
          done
      fi
      if [[ "$nimbus_fileset" != "c1a" && "$nimbus_fileset" != "c1b" ]]; then
          echo "ERROR: cannot determine Nimbus fileset (got '${nimbus_fileset}')."
          echo "       Run from /lfs-c1a or /lfs-c1b, or set NIMBUS_FILESET to c1a or c1b.  ABORT!"
          exit 1
      fi
      export NIMBUS_FILESET="$nimbus_fileset"   # also forwarded to batch jobs by ush/sub_nimbus
      nimbus_root="/lfs-${NIMBUS_FILESET}"

      # Work area.  The directory name under work/ need not equal $USER
      # (e.g. USER=first_last_hpc_noaa_gov, work dir first_last).
      # Override with NIMBUS_WORK=<full path>.
      nimbus_work="${NIMBUS_WORK:-}"
      if [[ -z "$nimbus_work" ]]; then
          for nimbus_n in "${USER:-}" "${USER%_hpc_noaa_gov}" "${LOGNAME:-}"; do
              if [[ -n "$nimbus_n" && -d "$nimbus_root/work/$nimbus_n" ]]; then
                  nimbus_work="$nimbus_root/work/$nimbus_n"
                  break
              fi
          done
      fi
      if [[ -z "$nimbus_work" || ! -d "$nimbus_work" ]]; then
          echo "ERROR: no work directory found under $nimbus_root/work for user '${USER}' (tried \$USER, \$USER without _hpc_noaa_gov, \$LOGNAME)."
          echo "       Set NIMBUS_WORK to your work directory.  ABORT!"
          exit 1
      fi
      export nimbus_work

      # Slurm partition depends on the fileset: c1a jobs run in "compute",
      # c1b jobs run in "compute-c1b".  Override with partition=<name>.
      if [[ "$NIMBUS_FILESET" = "c1b" ]]; then
          export partition="${partition:-compute-c1b}"
      else
          export partition="${partition:-compute}"
      fi

      export queue="${queue:-dev}"
      export group="${group:-global}"
      export noscrub="${noscrub:-$nimbus_work/noscrub}"
      if [[ "$cmaketest" = "false" ]]; then
          export basedir="${basedir:-$nimbus_work/git/gsi}"
      fi
      export ptmp="${ptmp:-$nimbus_work/stmp/$ptmpName}"

      # Canned case data.  For now it is fixed to the CASES tree in the home
      # directory of the fileset being used.  Override with casesdir=<path>.
      export casesdir="${casesdir:-/home/russ_treadon_hpc_noaa_gov/home-${NIMBUS_FILESET}/CASES/regtest}"

      # Guard rails: refuse the dynamic tier and paths on the other fileset,
      # and fail early (not silently) when required inputs are missing.
      other_fs="c1a"; [[ "$NIMBUS_FILESET" = "c1a" ]] && other_fs="c1b"
      for nimbus_v in noscrub ptmp casesdir basedir; do
          nimbus_val="${!nimbus_v:-}"
          [[ -n "$nimbus_val" ]] || continue
          if [[ "$nimbus_val" == /lfs/* ]]; then
              echo "ERROR: $nimbus_v=$nimbus_val is on /lfs (shared dynamic tier); use /lfs-${NIMBUS_FILESET}/... instead.  ABORT!"
              exit 1
          fi
          nimbus_real=$(readlink -f "$nimbus_val" 2>/dev/null || echo "$nimbus_val")
          if [[ "$nimbus_real" == /lfs-${other_fs}/* ]]; then
              echo "ERROR: $nimbus_v=$nimbus_val is on fileset $other_fs but this run uses $NIMBUS_FILESET; compute nodes cannot see it.  ABORT!"
              exit 1
          fi
      done
      if [[ ! -d "$casesdir" ]]; then
          echo "ERROR: canned case directory casesdir=$casesdir does not exist.  ABORT!"
          exit 1
      fi
      mkdir -p "$(dirname "$ptmp")" "$noscrub" || { echo "ERROR: cannot create $(dirname "$ptmp") or $noscrub.  ABORT!"; exit 1; }
      if [[ "$cmaketest" = "false" && ! -d "$basedir" ]]; then
          echo "ERROR: basedir=$basedir does not exist.  ABORT!"
          exit 1
      fi
      echo "Nimbus fileset: $NIMBUS_FILESET  work: $nimbus_work  casesdir: $casesdir"
      unset nimbus_p nimbus_n nimbus_v nimbus_val nimbus_real other_fs

      export check_resource="no"
      export accnt="${accnt:-GFS-DEV}"
  ;;

  Orion | Hercules)
      export local_or_default="${local_or_default:-/work3/noaa/da/$LOGNAME}"
      if [ -d $local_or_default ]; then
         export noscrub="$local_or_default/noscrub"
      elif [ -d /work3/noaa/global/$LOGNAME ]; then
         export noscrub="/work3/noaa/global/$LOGNAME/noscrub"
      fi

      export queue="${queue:-batch}"

      if [[ "${machine}" == "Orion" ]]; then
         export partition="${partition:-orion}"
      else
         export partition="${partition:-hercules}"
      fi

      export group="${group:-global}"
      if [[ "$cmaketest" = "false" ]]; then
         export basedir="/work3/noaa/da/$LOGNAME/gsi"
      fi
      export ptmp="${ptmp:-/work3/noaa/stmp/$LOGNAME/${machine}/$ptmpName}"

      export casesdir="/work3/noaa/da/rtreadon/CASES/regtest"

      export check_resource="no"
      export accnt="${accnt:-da-cpu}"
  ;;
  Hera)

    export local_or_default="${local_or_default:-/scratch3/NCEPDEV/da/$LOGNAME}"
    if [ -d $local_or_default ]; then
      export noscrub="$local_or_default/noscrub"
    elif [ -d /scratch3/NCEPDEV/global/$LOGNAME ]; then
      export noscrub="/scratch3/NCEPDEV/global/$LOGNAME/noscrub"
     elif [ -d /scratch4/BMC/gsienkf/$LOGNAME ]; then
      export noscrub="/scratch4/BMC/gsienkf/$LOGNAME"
    fi

    export group="${group:-global}"
    export queue="${queue:-batch}"
    if [[ "$cmaketest" = "false" ]]; then
      export basedir="/scratch3/NCEPDEV/da/$LOGNAME/git/gsi"
    fi

    export ptmp="${ptmp:-/scratch3/NCEPDEV/stmp/$LOGNAME/${machine}/$ptmpName}"

    export casesdir="/scratch3/NCEPDEV/da/Russ.Treadon/CASES/regtest"

    export check_resource="no"
    export accnt="${accnt:-da-cpu}"

    #  On Hera, there are no scrubbers to remove old contents from stmp* directories.
    #  After completion of regression tests, will remove the regression test subdirecories
    export clean=".false."
  ;;
  Ursa)

    export local_or_default="${local_or_default:-/scratch3/NCEPDEV/da/$LOGNAME}"
    if [ -d $local_or_default ]; then
      export noscrub="$local_or_default/noscrub"
    elif [ -d /scratch3/NCEPDEV/global/$LOGNAME ]; then
      export noscrub="/scratch3/NCEPDEV/global/$LOGNAME/noscrub"
     elif [ -d /scratch4/BMC/gsienkf/$LOGNAME ]; then
      export noscrub="/scratch4/BMC/gsienkf/$LOGNAME"
    fi

    export group="${group:-global}"
    export queue="${queue:-batch}"
    if [[ "$cmaketest" = "false" ]]; then
      export basedir="/scratch3/NCEPDEV/da/$LOGNAME/git/gsi"
    fi

    export ptmp="${ptmp:-/scratch3/NCEPDEV/stmp/$LOGNAME/$ptmpName}"

    export casesdir="/scratch3/NCEPDEV/da/Russ.Treadon/CASES/regtest"

    export check_resource="no"
    export accnt="${accnt:-da-cpu}"

    #  On Ursa, there are no scrubbers to remove old contents from stmp* directories.
    #  After completion of regression tests, will remove the regression test subdirecories
    export clean=".false."
  ;;
  noaacloud)

    export noscrub="${noscrub:-/contrib/$USER/noscrub}"
    export group="${group:-$USER}"
    export queue="${queue:-batch}"
    export ptmp="${ptmp:-/lustre/$USER/ptmp}"
    export casesdir="${casesdir:-/lustre/GSI_RTs}"
    export partition="${partition:-compute}"
    export check_resource="no"
    export accnt="${accnt:-}"
    export clean=".false."
  ;;

  *)
    echo "Regression tests are not setup on '$machine', ABORT!"
    exit 1
  ;;
esac

# We are dealing with *which* endian files
export endianness="Big_Endian"

# Paths to tmpdir and savedir base on ptmp
export tmpdir="$ptmp"
export savdir="$ptmp"

# Variables with the same values are defined below.

# Default resolution
export JCAP="62"

# Case Study analysis dates
if [[ "${machine}" == "noaacloud" ]]; then
  # due to unavailable unrestricted versions of obs data 
  # for 2024022300 noaacloud uses its own global date
  export global_adate="2021122100"
else
  export global_adate="2024022300"
fi
export rtma_adate="2020022420"
export rrfs_enkf_adate="2023061012"
export rrfs_3denvar_rdasens_adate="2023061012"
export hafs_envar_adate="2020082512"

# Paths for canned case data.
export global_data="$casesdir/gfs/prod"
export rtma_obs="$casesdir/regional/rtma_binary/$rtma_adate"
export rtma_ges="$casesdir/regional/rtma_binary/$rtma_adate"
export rrfs_enkf_diag="$casesdir/regional/rrfs/$rrfs_enkf_adate/diag"
export rrfs_enkf_ges="$casesdir/regional/rrfs/$rrfs_enkf_adate/ens"
export rrfs_3denvar_rdasens_obs="$casesdir/regional/rrfs/$rrfs_3denvar_rdasens_adate/obs"
export rrfs_3denvar_rdasens_ges="$casesdir/regional/rrfs/$rrfs_3denvar_rdasens_adate/ges"
export rrfs_3denvar_rdasens_ens="$casesdir/regional/rrfs/$rrfs_3denvar_rdasens_adate/ens"
export hafs_envar_obs="$casesdir/regional/hafs_RTdata/$hafs_envar_adate/obs"
export hafs_envar_ges="$casesdir/regional/hafs_RTdata/$hafs_envar_adate/ges"
export hafs_envar_ens="$casesdir/regional/hafs_RTdata/$hafs_envar_adate/ens"


# Define type of GPSRO data to be assimilated (refractivity or bending angle)
export gps_dtype="gps_bnd"

# Regression vfydir
export regression_vfydir="$noscrub/regression"

# Define debug variable - If you want to run the debug tests, set this variable to .true.  Default is .false.
export debug=".false."

# Define parameters for global_4denvar
export minimization="lanczos"  # If "lanczos", use sqrtb lanczos minimization algorithm.  Otherwise use "pcgsoi".
export nhr_obsbin="6"          # Time window for observation binning.  Use "6" for 3d4dvar test.  Otherwise use "1"

# Define parameters for hybrid ensemble option test.
# (default is set to false, so no hybrid ensemble option test.)

export HYBENS_GLOBAL=".false."
export ENSEMBLE_SIZE_GLOBAL="10"
export HYBENS_UV_GLOBAL=".true."
export BETA_S0_GLOBAL="0.5"
export HYBENS_HOR_SCALE_GLOBAL="1500"
export HYBENS_VER_SCALE_GLOBAL="20"
export GENERATE_ENS_GLOBAL=".true."
export HYBENS_ANISO_GLOBAL=".false."

export HYBENS_REGIONAL=".false."
export ENSEMBLE_SIZE_REGIONAL="10"
export HYBENS_UV_REGIONAL=".true."
export BETA_S0_REGIONAL="0.5"
export HYBENS_HOR_SCALE_REGIONAL="1500"
export HYBENS_VER_SCALE_REGIONAL="20"
export GENERATE_ENS_REGIONAL=".true."
export HYBENS_ANISO_REGIONAL=".false."
export NLON_ENS_REGIONAL="0"
export NLAT_ENS_REGIONAL="0"
export JCAP_ENS_REGIONAL="0"
export JCAP_ENS_TEST_REGIONAL="0"

# Toggle EnKF update code bias correction flag: lupd_satbiasc
# TRUE  =        compute and update radiance bias correction
# FALSE = do NOT compute or  update radiance bias correction
# default is FALSE (as done in NCEP operations)
export lupd_satbiasc=".false."
