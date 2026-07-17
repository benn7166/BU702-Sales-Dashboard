#!/bin/bash
# One-click launcher for the BDMA Sales Dashboard (Mac)
# Double-click this file in Finder to open the dashboard in your browser.

# Move to the folder this script lives in, so relative paths (data/) work
cd "$(dirname "$0")"

echo "Starting BDMA Sales Dashboard..."
echo "This will open automatically in your browser. Do not close this window while using the dashboard."

Rscript -e "shiny::runApp('.', launch.browser = TRUE)"
