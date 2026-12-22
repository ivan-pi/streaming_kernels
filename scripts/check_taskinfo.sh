#!/bin/bash

./streaming_kernels &                     # Launch the executable in background
PID=$!                                # Get its PID
echo "Started my_executable with PID $PID"
sleep 0.1                             # Optional: let it initialize
sudo taskinfo $PID                    # Run taskinfo