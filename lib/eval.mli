open Types

val eval_expr : environment -> expr -> expr
val eval_mutop : mutop_environment -> mutop -> mutop_environment * exprtype * expr option
