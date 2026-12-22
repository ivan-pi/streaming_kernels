
# Results

* CPU: Nvidia Grace
* Commit: [02684b3](https://github.com/ivan-pi/streaming_kernels/commit/02684b398ad88d70f6f2d97ddad9cf7114366f88) (13.01.2025)
* Test size: 76677120 (5 × 117 MB)
* Max threads: 72

In all cases we run the tests with:

```
OMP_PLACES=cores OMP_PROC_BIND=spread ./scripts/launch_threads.sh
```

## gfortran + OpenMP

```
make FC=gfortran FFLAGS="-O3 -mcpu=native -ffast-math -fopenmp -DSK_OMP_PARALLEL_DO"
```
* bench_results_20260113_171705.zip

## crayftn + OpenMP

```
make FC=crayftn FFLAGS="-O3 -fopenmp -DSK_OMP_PARALLEL_DO"
```
* bench_results_20260113_173012.zip

Lookout for the environment variables:
- CRAY_CPU_TARGET (should be set to `arm-grace`)
- LIBSCI_ARCH_OVERRIDE (should be set to `grace`)

## gfortran + BLAS (libsci)

Run 1 (without DAXBPY):
```
module load PrgEnv-gnu
make FC=gfortran FFLAGS="-O3 -mcpu=native -DSK_BLAS -L$CRAY_LIBSCI_PREFIX/lib -lsci_gnu_mp"
```
```
bench_results_20260113_174451.zip
```

Run 2 (with DAXPBY):

```
make FC=gfortran FFLAGS="-O3 -mcpu=native -DSK_BLAS -DHAVE_DAXBPY -L$CRAY_LIBSCI_PREFIX/lib -lsci_gnu_mp"
```

```
bench_results_20260113_183702.zip
```

## gfortran + BLAS (NVPL)

* NVPL Version: 25.11 (November 2025)

```
module load PrgEnv-gnu
export NVPL_ROOT=$HOME/nvpl-linux-sbsa-25.11
export LD_LIBRARY_PATH=$NVPL_ROOT/lib:$LD_LIBRARY_PATH
$ make FC=gfortran FFLAGS="-O3 -mcpu=native -ffast-math -fopenmp -DSK_BLAS -DHAVE_DAXPBY -L$NVPL_ROOT/lib -lnvpl_blas_lp64_gomp"
```

BLAS Level 1 are still not multi-threaded.

Send feedback to:
nvpl-interest-ext@exchange.nvidia.com

We can apply our own OpenMP parallelism:
```
make FC=gfortran FFLAGS="-O3 -mcpu=native -ffast-math -fopenmp -DSK_BLAS_OMP_SPMD -DHAVE_DAXPBY -L$NVPL_ROOT/lib -lnvpl_blas_lp64_seq"
```

## gfortran + BLAS (ArmPL)

* ArmPL Revision: 25071

I installed and unpacked the image.

```
module load PrgEnv-gnu
export ARMPL_ROOT=$HOME/armpl/armpl_25.07.1_gcc/
export LD_LIBRARY_PATH=$ARMPL_ROOT/lib:$LD_LIBRARY_PATH
```

```
make FC=gfortran FFLAGS="-O3 -mcpu=native -ffast-math -D SK_BLAS -DUSE_ARM_PL -DHAVE_DAXPBY -fopenmp -L$ARMPL_ROOT/lib -larmpl_lp64_mp"
```

Result: `bench_results_20260113_205823.zip`

# BLAS Level 1 Testing

- Thread throttling
- Peak bandwidth
- Accuracy (DNRM2)

