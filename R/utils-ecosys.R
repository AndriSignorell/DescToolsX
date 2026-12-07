

# internal utilities for the DescToolsX ecosystem
#    ( to be used in every package, where needed, 
#      copy and update when edited! )


## ============================================================
## CONSOLIDATION CHECKLIST (run across package)
## ============================================================

# Replace patterns like:
# inDots(..., arg="type", default="bca")
# inDots(..., arg="R", default=999)
# inDots(..., arg="parallel", default="no")
# inDots(..., arg="ncpus", default=...)

# With:
# boot_args <- .extractBootArgs(list(...))

# Search targets:
# grep -R "inDots" .
# grep -R "type =" .
# grep -R "R =" .
# grep -R "parallel =" .
# grep -R "ncpus =" .

# Goal:
# unify ALL bootstrap argument handling via .extractBootArgs()

## ============================================================
## END
## ============================================================
