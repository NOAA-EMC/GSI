help([[
]])

prepend_path("MODULEPATH", "/apps/contrib/spack-stack/spack-stack-2.2.0/envs/ue-oneapi-2025.3.1/modules/Core")

local stack_oneapi_ver=os.getenv("stack_oneapi_ver") or "2025.3.1"
local stack_intel_oneapi_mpi_ver=os.getenv("stack_intel_oneapi_mpi_ver") or "2021.17"

local intel_oneapi_mkl_ver=os.getenv("intel_oneapi_mkl_ver") or "2025.3"
local python_ver=os.getenv("python_ver") or "3.13.13"
local cmake_ver=os.getenv("cmake_ver") or "3.31.11"
local crtm_ver=os.getenv("crtm_ver") or "3.1.5"
local crtm_fix_ver=os.getenv("crtm_fix_ver") or "3.1.2.0"

load(pathJoin("stack-intel-oneapi-compilers", stack_oneapi_ver))
load(pathJoin("stack-intel-oneapi-mpi", stack_intel_oneapi_mpi_ver))
load(pathJoin("intel-oneapi-mkl", intel_oneapi_mkl_ver))
load(pathJoin("python", python_ver))
load(pathJoin("cmake", cmake_ver))
load(pathJoin("crtm", crtm_ver))

load("gsi_common")

pushenv("CFLAGS", "-xHOST")
pushenv("FFLAGS", "-xHOST")

setenv("CC","mpiicx")
setenv("CXX","mpiicpx")
setenv("FC","mpiifx")

pushenv("GSI_BINARY_SOURCE_DIR", "/work2/noaa/global/role-global/fix/gsi/20251105")
setenv("CRTM_FIX", pathJoin("/work2/noaa/global/role-global/fix/crtm", "v" .. crtm_fix_ver))

whatis("Description: GSI environment on Hercules with Intel Compilers")
