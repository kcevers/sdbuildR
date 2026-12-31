# setup.jl - Sets up the Julia environment of sdbuildR (see install_julia_env())

println("Setting up Julia environment for sdbuildR...\n\n")

using Pkg

# Use the environment path provided by R (install_julia_env), falling back to
# the directory of this script if setup.jl is run directly.
env_path = isdefined(Main, :sdbuildR_env_path) ? sdbuildR_env_path : @__DIR__
Pkg.activate(env_path)

# Compile once at the end, when the versions of all packages are known
ENV["JULIA_PKG_PRECOMPILE_AUTO"] = "0"

# SystemDynamicsBuildR.jl from GitHub or, to develop it, from the local copy that
# the environment variable SDBUILDR_JULIA_PKG_PATH points to
pkg_path = get(ENV, "SDBUILDR_JULIA_PKG_PATH", "")
if isempty(pkg_path)
    println("\nInstalling SystemDynamicsBuildR.jl from GitHub...")
    Pkg.add(url = "https://github.com/kcevers/SystemDynamicsBuildR.jl", rev = "v0.6.0")
else
    println("\nUsing SystemDynamicsBuildR.jl from ", pkg_path, "...")
    Pkg.develop(path = pkg_path)
end

# Install the other dependencies
println("\nInstalling dependencies...")
Pkg.instantiate()

# Optional packages (see julia_extras() in R/use_julia.R)
extras = isdefined(Main, :sdbuildR_extras) ? sdbuildR_extras : String[]
if !isempty(extras)
    println("\nInstalling extras: ", join(extras, ", "), "...")
    Pkg.add(extras)
end

# Precompile packages for faster loading
println("\nPrecompiling packages...")
Pkg.precompile()

println("\nSetup complete!")

