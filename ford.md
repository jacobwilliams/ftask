---
project: ftask
summary: Run tasks asynchronously, in parallel with OpenMP, in the order given by a directed acyclic graph.
author: Jacob Williams
github: https://github.com/jacobwilliams
project_github: https://github.com/jacobwilliams/ftask
license: bsd
src_dir: ./src
output_dir: ./doc
preprocess: true
fpp_extensions: F90
display: public
         protected
source: true
graph: true
search: true
extra_mods: dag_module:https://jacobwilliams.github.io/daglib/
            iso_fortran_env:https://gcc.gnu.org/onlinedocs/gfortran/ISO_005fFORTRAN_005fENV.html
            omp_lib:https://www.openmp.org/spec-html/5.0/openmpch3.html
md_extensions: markdown.extensions.toc
---

{!README.md!}
