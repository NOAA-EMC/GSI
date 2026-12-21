help([[
]])

-- Nimbus has two filesets (c1a, c1b) with identical spack-stack trees under
-- /lfs-<fileset>/work/...  Select the fileset in this order:
--   1. NIMBUS_FILESET environment variable (c1a or c1b)
--   2. the real path of this modulefile
--   3. the current working directory
local function fileset_from_path(path)
  return path and path:match("^/lfs%-(c1[ab])/") or nil
end
local function realpath(path)
  local out = capture("readlink -f " .. path)
  if out == nil or out == "" then return path end
  return (out:gsub("%s+$", ""))
end
local nimbus_fileset = os.getenv("NIMBUS_FILESET")
if nimbus_fileset == nil or nimbus_fileset == "" then
  nimbus_fileset = fileset_from_path(realpath(myFileName()))
                or fileset_from_path(realpath(os.getenv("PWD") or "/"))
end
if nimbus_fileset ~= "c1a" and nimbus_fileset ~= "c1b" then
  LmodError("gsi_nimbus.oneapi: cannot determine Nimbus fileset. Set NIMBUS_FILESET to c1a or c1b.")
end
local stack_root = "/lfs-" .. nimbus_fileset .. "/work/alexander_richert/stack/spack-stack"
local crtm_env = stack_root .. "/envs/crtm-2.4.0.1-flags-oneapi-2026.1.0-addon"
local crtm_prefix = crtm_env .. "/i/crtm-2.4.0.1-flagfix-aryg62t"
if not isDir(crtm_env .. "/modules_flat/Core") then
  LmodError("gsi_nimbus.oneapi: spack-stack tree not found: " .. crtm_env)
end
setenv("NIMBUS_FILESET", nimbus_fileset)

prepend_path("MODULEPATH", "/opt/intel/oneapi/mpi/2021.18/etc/modulefiles/mpi")
prepend_path("MODULEPATH", crtm_env .. "/modules_flat/Core")

local stack_intel_mpi_ver=os.getenv("stack_intel_mpi_ver") or "2021.18"
local cmake_ver=os.getenv("cmake_ver") or "3.31.11"
local python_ver=os.getenv("python_ver") or "3.11.15"
local python_venv_ver=os.getenv("python_venv_ver") or "1.0"
local py_setuptools_ver=os.getenv("py_setuptools_ver") or "73.0.1"
local py_numpy_ver=os.getenv("py_numpy_ver") or "1.26.4"
local openblas_ver=os.getenv("openblas_ver") or "0.3.33"

load(pathJoin("mpi", stack_intel_mpi_ver))
load(pathJoin("cmake", cmake_ver))
-- The flat spack-stack tree uses prereq() (no autoloading), so load the
-- dependencies of the modules below explicitly and in dependency order.
for _, m in ipairs({"glibc/2.34", "zlib/1.3.2", "gettext/1.0", "sqlite/3.53.1",
                    "util-linux-uuid/2.41", "zstd/1.5.7", "nghttp2/1.67.1",
                    "curl/8.20.0", "hdf5/1.14.5", "git-lfs/3.7.1"}) do
  load(m)
end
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
local crtm_fix_ver=os.getenv("crtm_fix_ver") or "2.4.0.1_emc"
local gsi_ncdiag_ver=os.getenv("gsi_ncdiag_ver") or "1.1.3"

load(pathJoin("netcdf-c", netcdf_c_ver))
load(pathJoin("netcdf-fortran", netcdf_fortran_ver))

load(pathJoin("openblas", openblas_ver))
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
load(pathJoin("crtm-fix", crtm_fix_ver))
load(pathJoin("crtm", crtm_ver))

load(pathJoin("gsi-ncdiag", gsi_ncdiag_ver))


setenv("CC","mpiicx")
setenv("CXX","mpiicpx")
setenv("FC","mpiifx")

-- TODO:  Remove when official oneAPI crtm is updated on Nimbus
prepend_path("LD_LIBRARY_PATH", crtm_prefix .. "/lib", ":")
prepend_path("DYLD_LIBRARY_PATH", crtm_prefix .. "/lib", ":")
prepend_path("CPATH", crtm_prefix .. "/include", ":")
prepend_path("CMAKE_PREFIX_PATH", crtm_prefix .. "/.", ":")
setenv("crtm_ROOT", crtm_prefix)
setenv("CRTM_INC", crtm_prefix .. "/include")
setenv("CRTM_LIB", crtm_prefix .. "/lib/libcrtm.a")

-- Per-user home is fileset-specific on Nimbus (/lfs-<fileset>/home/<user>).
-- If the directory is absent, leave GSI_BINARY_SOURCE_DIR unset so CMake downloads the fix files.
local gsi_binary_source_dir=os.getenv("GSI_BINARY_SOURCE_DIR")
if gsi_binary_source_dir == nil or gsi_binary_source_dir == "" then
  local default_dir = "/lfs-" .. nimbus_fileset .. "/home/" .. (os.getenv("USER") or "") .. "/fix/gsi/20260224"
  if isDir(default_dir) then gsi_binary_source_dir = default_dir end
end
if gsi_binary_source_dir ~= nil then
  pushenv("GSI_BINARY_SOURCE_DIR", gsi_binary_source_dir)
end

whatis("Description: GSI environment on Nimbus with Intel Compilers")
