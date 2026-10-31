open Types

val unify : constraints -> constraints

val substitute : constraints -> exprtype -> exprtype

val annotate : constraints -> expr -> expr

val recon : context -> expr -> exprtype * constraints * expr

val infer: expr -> expr

val infer_mutop: context -> mutop -> mutop 
