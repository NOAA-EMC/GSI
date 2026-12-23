help([[
]])

prepend_path("MODULEPATH", "/opt/intel/oneapi/mpi/2021.18/etc/modulefiles/mpi")
prepend_path("MODULEPATH", "/lfs-c1b/work/alexander_richert/stack/spack-stack/envs/nco-sci-oneapi-2026.1.0/modules_flat/Core")
prepend_path("MODULEPATH", "/lfs-c1b/work/alexander_richert/stack/spack-stack/envs/g2-3.4.5-oneapi-2026.1.0-addon/modules_flat/Core")
prepend_path("MODULEPATH", "/lfs-c1b/work/alexander_richert/stack/spack-stack/envs/crtm-2.4.0.1-flags-oneapi-2026.1.0-addon/modules_flat/Core")

local stack_intel_mpi_ver=os.getenv("stack_intel_mpi_ver") or "2021.18"
local cmake_ver=os.getenv("cmake_ver") or "3.31.11"
local python_ver=os.getenv("python_ver") or "3.11.15"
local python_venv_ver=os.getenv("python_venv_ver") or "1.0"
local py_setuptools_ver=os.getenv("py_setuptools_ver") or "73.0.1"
local py_numpy_ver=os.getenv("py_numpy_ver") or "1.26.4"
local openblas_ver=os.getenv("openblas_ver") or "0.3.33"

load(pathJoin("mpi", stack_intel_mpi_ver))
load(pathJoin("cmake", cmake_ver))
load(pathJoin("python", python_ver))

local netcdf_c_ver=os.getenv("netcdf_c_ver") or "4.9.2"
local netcdf_fortran_ver=os.getenv("netcdf_fortran_ver") or "4.6.1"

local bufr_ver=os.getenv("bufr_ver") or "12.3.0"
local bacio_ver=os.getenv("bacio_ver") or "2.4.1"
local w3emc_ver=os.getenv("w3emc_ver") or "2.13.0"
local ip_ver=os.getenv("ip_ver") or "5.4.0"
local sigio_ver=os.getenv("sigio_ver") or "2.3.3"
local sfcio_ver=os.getenv("sfcio_ver") or "1.4.2"
local nemsio_ver=os.getenv("nemsio_ver") or "2.5.5"
local wrf_io_ver=os.getenv("wrf_io_ver") or "1.3.0"
local ncio_ver=os.getenv("ncio_ver") or "1.1.2"
local crtm_ver=os.getenv("crtm_ver") or "2.4.0.1-flagfix"
if crtm_ver == "2.4.0.1" then
  crtm_ver = "2.4.0.1-flagfix"
end
local crtm_fix_ver=os.getenv("crtm_fix_ver") or "2.4.0.1_emc"
local gsi_ncdiag_ver=os.getenv("gsi_ncdiag_ver") or "1.1.3"

load(pathJoin("netcdf-c", netcdf_c_ver))
load(pathJoin("netcdf-fortran", netcdf_fortran_ver))

load(pathJoin("python-venv", python_venv_ver))
load(pathJoin("py-setuptools", py_setuptools_ver))
load(pathJoin("py-numpy", py_numpy_ver))
load(pathJoin("bufr", bufr_ver))
load(pathJoin("bacio", bacio_ver))
load(pathJoin("w3emc", w3emc_ver))
load(pathJoin("ip", ip_ver))
load(pathJoin("sigio", sigio_ver))
load(pathJoin("sfcio", sfcio_ver))
load(pathJoin("nemsio", nemsio_ver))
load(pathJoin("wrf-io", wrf_io_ver))
load(pathJoin("ncio", ncio_ver))
load(pathJoin("crtm", crtm_ver))
load(pathJoin("crtm-fix", crtm_fix_ver))

load(pathJoin("gsi-ncdiag", gsi_ncdiag_ver))

load(pathJoin("openblas", openblas_ver))

local ncio_root=os.getenv("ncio_ROOT")
if ncio_root then
  ncio_root=ncio_root:gsub("^/work/", "/lfs-c1b/work/")
  setenv("ncio_ROOT", ncio_root)
  prepend_path("CMAKE_PREFIX_PATH", ncio_root)
  setenv("NCIO_INC", pathJoin(ncio_root, "include"))
  setenv("NCIO_LIB", pathJoin(ncio_root, "lib64/libncio.a"))
  setenv("NCIO_LIBDIR", pathJoin(ncio_root, "lib64/libncio.a"))
end
local cmake_prefix=os.getenv("CMAKE_PREFIX_PATH")
if cmake_prefix then
  setenv("CMAKE_PREFIX_PATH", cmake_prefix:gsub("/work/alexander_richert/", "/lfs-c1b/work/alexander_richert/"))
end

setenv("CC","mpiicx")
setenv("CXX","mpiicpx")
setenv("FC","mpiifx")

local gsi_binary_source_dir=os.getenv("GSI_BINARY_SOURCE_DIR") or "/lfs-c1b/work/global-workflow-data/global_workflow_ics/fix/gsi/20251105"
pushenv("GSI_BINARY_SOURCE_DIR", gsi_binary_source_dir)

whatis("Description: GSI environment on Nimbus with Intel Compilers")
