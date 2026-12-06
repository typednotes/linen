/- Per-table, per-operation column and predicate permissions. -/
import Linen.Control.Monad.Effect.PostgreSQL
import Linen.Control.Monad.Effect.Restricted

namespace Control.Monad.Effect.PostgreSQL

/-- A rule for one table and statement kind. Column allowlists are exact. -/
structure StatementRule where
  /-- The only table this rule covers. -/
  table : Table
  /-- The only statement kind this rule covers. -/
  operation : Op
  /-- Explicit selected or assigned columns. -/
  columns : List String := []
  /-- Columns that may be used in a caller-supplied predicate. -/
  predicateColumns : List String := []
  /-- Require this exact condition as a conjunct of the WHERE expression.
      Rules that set it do not admit INSERT statements. -/
  requiredFilter : Option Cond := none

private def referencedColumns : Cond → List String
  | .eq column _ => [column]
  | .and left right | .or left right => referencedColumns left ++ referencedColumns right

private def containsConjunct (required : Cond) (condition : Cond) : Bool :=
  decide (required = condition) || match condition with
    | .and left right => containsConjunct required left || containsConjunct required right
    | _ => false

private def StatementRule.allowsFilter (rule : StatementRule) (filter : Option Cond) : Bool :=
  (filter.map (fun condition => (referencedColumns condition).all rule.predicateColumns.contains)).getD true &&
    match rule.requiredFilter with
    | none => true
    | some required => (filter.map (containsConjunct required)).getD false

/-- Check the table, operation, written or projected columns, and the predicate.
    A wildcard SELECT is refused because it has no explicit column list. -/
def StatementRule.allows (rule : StatementRule) (query : Query) : Bool :=
  rule.table == query.table && rule.operation == query.op && match query with
  | .select _ columns filter =>
    !columns.isEmpty && columns.all rule.columns.contains && rule.allowsFilter filter
  | .insert _ columns values =>
    !columns.isEmpty && columns.length == values.length && columns.all rule.columns.contains &&
      rule.requiredFilter.isNone
  | .update _ assignments filter =>
    !assignments.isEmpty && assignments.all (fun (column, _) => rule.columns.contains column) &&
      rule.allowsFilter filter
  | .delete _ filter => rule.allowsFilter filter

/-- Apply the statement policy to a request that already satisfies its base capability. -/
def StatementRule.allowsRequest {cap : Capability} (rule : StatementRule) {α : Type} :
    PostgreSQL cap α → Bool
  | .query _ query _ _ | .command query _ _ _ => rule.allows query

/-- A PostgreSQL effect whose otherwise authorized statements also need a
    matching table, operation, column and predicate rule. -/
abbrev RestrictedPostgreSQL (cap : Capability) (rules : List StatementRule) :=
  Restricted (base := PostgreSQL cap) (fun _ request => rules.any (·.allowsRequest request))

/-- Execute a capability-scoped statement that also satisfies a statement rule. -/
def sendRestricted {cap : Capability} {effects : List (Type → Type)} {α : Type}
    (rules : List StatementRule) [Data.OpenUnion.Member (RestrictedPostgreSQL cap rules) effects]
    (request : PostgreSQL cap α) (allowed : rules.any (·.allowsRequest request) = true := by decide) :
    Eff effects α :=
  send (effs := effects) (eff := RestrictedPostgreSQL cap rules) (.request request allowed)

/-- Interpret refined queries on an existing, trusted connection. -/
def runRestrictedSession {cap : Capability} {rules : List StatementRule} {α : Type}
    (action : Eff [RestrictedPostgreSQL cap rules] α) :=
  runSession cap (Restricted.expand action)

/-- Acquire the connection specified by the database capability and run the
    refined computation with the host's password. -/
def runRestrictedPostgreSQL {cap : Capability} {rules : List StatementRule} {α : Type}
    (password : String) (action : Eff [RestrictedPostgreSQL cap rules] α) :=
  runPostgreSQL cap password (Restricted.expand action)

end Control.Monad.Effect.PostgreSQL
