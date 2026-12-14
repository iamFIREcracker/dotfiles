#!/usr/bin/env bash

set -e
set -u
set -o pipefail

powershell.exe -NoProfile -Command "Get-Clipboard -TextFormatType Html" | ~/bin/html-to-markdown.sh
