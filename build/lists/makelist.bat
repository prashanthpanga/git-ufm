#-------------------------------------------------------------------------------
# In this file you define the order of compilation, default: pll, fmb, mmb, rdf
#-------------------------------------------------------------------------------
#
echo off
dir /B *.pll        > default.list
dir /B *.fmb       >> default.list
dir /B *.mmb       >> default.list
dir /B *.rdf       >> default.list