#!/usr/bin/env python3
"""
rlwrap filter for llm-chat that automatically wraps multi-line input
in !multi markers
"""

import sys
import os

if 'RLWRAP_FILTERDIR' in os.environ:
    sys.path.append(os.environ['RLWRAP_FILTERDIR'])
else:
    sys.path.append('.')

import rlwrapfilter

filter = rlwrapfilter.RlwrapFilter()


filter.help_text = '\n'.join([
    "Usage: rlwrap -z {0} node".format(__file__),
    "Automatically strips trailing multi-line markers from history file"
])

# Pass through output unchanged but track it for prompt handling
filter.output_handler = lambda output: output


def handle_history(line):
    """Strip trailing @@ markers from history lines"""
    while line.rstrip().endswith('@@'):
        line = line[:-2]
    return line.rstrip()


filter.history_handler = handle_history

filter.run()
