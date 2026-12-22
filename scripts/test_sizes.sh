#!/bin/bash

set -e

./streaming_kernels_blas -t "BS1" --log-range 1000:100000000:51
./streaming_kernels_blas -t "BS2" --log-range 1000:100000000:51
./streaming_kernels_blas -t "BS3" --log-range 1000:100000000:51
./streaming_kernels_blas -t "BS4" --log-range 1000:100000000:51
./streaming_kernels_blas -t "BS5" --log-range 1000:100000000:51