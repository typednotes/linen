/- Export a checked Cell's Lean type without dependencies on project definitions. -/
import Lean
import Linen.System.Cell
import Linen.System.Console.Ansi
import Linen.Control.Monad.Effect.Connector
import Linen.Control.Monad.Effect.Error
import Linen.Control.Monad.Effect.FileSystem
import Linen.Control.Monad.Effect.HTTP
import Linen.Control.Monad.Effect.ObjectStore
import Linen.Control.Monad.Effect.PostgreSQL
import Linen.Control.Monad.Effect.Producer
import Linen.Control.Monad.Effect.SecretStore
import Linen.Control.Monad.Effect.Trace
import Linen.Control.Observable

namespace System.Cell.SignatureView

open Lean Meta

private def libraryName (env : Environment) (name : Name) : Bool :=
  match env.getModuleIdxFor? name with
  | none => false
  | some index =>
    let mod := env.header.moduleNames[index.toNat]!
    [`Init, `Std, `Lean, `Linen].any (·.isPrefixOf mod)

private def signatureRun (name : Name) : Bool :=
  name == ``System.Cell.Signature.Run || name == ``System.Cell.Contract.Run ||
    name == ``System.Cell.Contract.signature || name == ``System.Cell.Contract.Input ||
    name == ``System.Cell.Contract.Output

private def expand : Nat → Expr → MetaM Expr
  | 0, _ => throwError "cell signature expansion exceeded its depth limit"
  | depth + 1, e => do
    let env ← getEnv
    match e with
    | .const name levels =>
      if libraryName env name && !signatureRun name then return e
      let some info := env.find? name | throwError "unknown signature constant '{name}'"
      let some value := info.value? | throwError
        "cannot inline '{privateToUserName name}' in a Cell signature; use an exposed definition over Lean or Linen types"
      expand depth (value.instantiateLevelParams info.levelParams levels)
    | .app fn arg =>
      let app := mkApp (← expand depth fn) (← expand depth arg)
      let reduced := app.headBeta
      if reduced != app then expand depth reduced else
        if let .const name _ := app.getAppFn then
          if (env.getProjectionFnInfo? name).isSome then
            let reduced ← whnf app
            if reduced != app then return ← expand depth reduced
        return app
    | .forallE name type body info =>
      let type ← expand depth type
      withLocalDecl name info type fun binder => do
        let body ← expand depth (body.instantiate1 binder)
        return .forallE name type (body.abstract #[binder]) info
    | .lam name type body info =>
      let type ← expand depth type
      withLocalDecl name info type fun binder => do
        let body ← expand depth (body.instantiate1 binder)
        return .lam name type (body.abstract #[binder]) info
    | .letE _ _ value body _ => expand depth (body.instantiate1 value)
    | .proj name index value =>
      let projection := .proj name index (← expand depth value)
      if let some reduced ← reduceProj? projection then return ← expand depth reduced
      unless libraryName env name do throwError "cannot inline projection from '{name}' in a Cell signature"
      return projection
    | .mdata _ value => expand depth value
    | .mvar _ => throwError "a Cell signature cannot contain unresolved metavariables"
    | _ => return e

/-- Expand exposed project definitions in a checked type without unfolding
    ordinary Lean or Linen library definitions. Reject nominal project types,
    opaque definitions, and any residual references to them. -/
def expandedType (type : Expr) : MetaM Expr := do
  let expanded ← expand 512 (← instantiateMVars type)
  let env ← getEnv
  for name in expanded.getUsedConstants do
    unless libraryName env name do throwError "non-library name '{name}' remains in the Cell signature"
  return expanded

/-- Print a checked signature with fully qualified names and no project notation. -/
def renderType (type : Expr) : MetaM String := do
  let expanded ← expandedType type
  withOptions (fun opts => opts.setBool `pp.fullNames true |>.setBool `pp.notation false
    |>.setBool `pp.fieldNotation false |>.setBool `pp.proofs true |>.setBool `pp.explicit true) do
    return (← ppExpr expanded).pretty 88

/-- Read the invocation type of a checked function, `Signature`, or `Contract`
    declaration. The last two are rendered as the function type they describe. -/
def declarationType (name : Name) : MetaM Expr := do
  let info ← getConstInfo name
  let declaration := mkConst name (info.levelParams.map mkLevelParam)
  let type ← whnf info.type
  if type.isConstOf ``System.Cell.Signature then
    return mkApp (mkConst ``System.Cell.Signature.Run) declaration
  if type.isConstOf ``System.Cell.Contract then
    return mkApp (mkConst ``System.Cell.Contract.Run) declaration
  return info.type

/-- A highlight range in the UTF-8 bytes of the plain Lean text. -/
structure Span where
  start : Nat
  stop : Nat
  kind : String
  deriving ToJson

/-- The expanded Lean type and optional syntax-highlight ranges for presentation. -/
structure View where
  text : String
  spans : List Span
  deriving ToJson

private def spans : Nat → String → Syntax → List Span
  | 0, _, _ => []
  | depth + 1, text, stx =>
    match stx with
    | .node _ _ args => args.toList.flatMap (spans depth text)
    | .missing => []
    | leaf => Id.run do
      let some range := leaf.getRange? (canonicalOnly := true) | return []
      if range.start.byteIdx ≥ range.stop.byteIdx then return []
      let token := range.start.extract text range.stop
      let kind := if leaf.isIdent then "identifier"
        else if token.startsWith "\"" || token.toList.head?.any Char.isDigit then "literal"
        else if token.toList.head?.any Char.isAlpha then "keyword" else "operator"
      return [{start := range.start.byteIdx, stop := range.stop.byteIdx, kind}]

private def view (env : Environment) (text : String) : IO View := do
  if text.any (fun c => c.toNat < 32 && c != '\n' && c != '\t' || c.toNat == 127) then
    throw (IO.userError "the expanded signature contains terminal control characters")
  let stx ← IO.ofExcept ((Parser.runParserCategory env `term text).mapError IO.userError)
  return {text, spans := spans 512 text stx}

/-- Render the same text with optional ANSI syntax colors. -/
def View.terminal (doc : View) (color : Bool) : String := Id.run do
  if !color then return doc.text
  let mut cursor : String.Pos.Raw := ⟨0⟩
  let mut out := ""
  for span in doc.spans do
    let start : String.Pos.Raw := ⟨span.start⟩
    let stop : String.Pos.Raw := ⟨span.stop⟩
    if start.byteIdx < cursor.byteIdx then continue
    let fg := match span.kind with
      | "identifier" => System.Console.Ansi.Color.cyan
      | "literal" => .green
      | "keyword" => .magenta
      | _ => .yellow
    out := out ++ cursor.extract doc.text start ++
      System.Console.Ansi.colored fg (start.extract doc.text stop)
    cursor := stop
  return out ++ cursor.extract doc.text ⟨doc.text.utf8ByteSize⟩

-- Contract records are data, even when signed. Admit a small grammar for plain
-- type terms; command/tactic/proof elaborators are deliberately unavailable.
private def infixTypes : List (Name × (Name × Bool)) :=
  [(`«term_×_», (``Prod, false)), (`«term_⊕_», (``Sum, false)),
   (`«term_+_», (``HAdd.hAdd, false)), (`«term_-_», (``HSub.hSub, false)),
   (`«term_*_», (``HMul.hMul, false)), (`«term_=_», (``Eq, false)),
   (`«term_<_», (``LT.lt, false)), (`«term_≤_», (``LE.le, false)),
   (`«term_>_», (``LT.lt, true)), (`«term_≥_», (``LE.le, true)),
   (`«term_∧_», (``And, false)), (`«term_∨_», (``Or, false))]

private def typeSyntax : Nat → Syntax → Bool
  | 0, _ => false
  | depth + 1, .node _ kind args =>
    (kind ∈ [`null, `hygieneInfo, `num, `str, `Lean.Parser.Term.arrow,
      `Lean.Parser.Term.depArrow, `Lean.Parser.Term.forall, `Lean.Parser.Term.fun,
      `Lean.Parser.Term.basicFun, `Lean.Parser.Term.paren, `Lean.Parser.Term.hygienicLParen,
      `Lean.Parser.Term.app, `Lean.Parser.Term.type, `Lean.Parser.Term.sort,
      `Lean.Parser.Term.prop, `Lean.Parser.Term.explicit, `Lean.Parser.Term.explicitUniv,
      `Lean.Parser.Term.explicitBinder, `Lean.Parser.Term.implicitBinder,
      `Lean.Parser.Term.strictImplicitBinder, `Lean.Parser.Term.instBinder, `Lean.Parser.Term.typeAscription,
      `«term[_]»] || (infixTypes.lookup kind).isSome) &&
    args.all (typeSyntax depth)
  | _, _ => true

private def typeApp (name : Name) (args : Array Syntax) : Syntax :=
  .node .none `Lean.Parser.Term.app #[mkIdent name, mkNullNode args]

-- Use explicit constructors rather than executing notation expanders from
-- a loaded environment. The parser supplied the node shape and separator tokens.
private def removeNotation : Nat → Syntax → Syntax
  | 0, stx => stx
  | depth + 1, .node info kind args =>
    let args := args.map (removeNotation depth)
    if kind == `«term[_]» then
      let items := args[1]!.getArgs.toList.zipIdx.filterMap fun (item, index) =>
        if index % 2 == 0 then some item else none
      items.foldr (fun item rest => typeApp ``List.cons #[item, rest]) (mkIdent ``List.nil)
    else match infixTypes.lookup kind with
      | some (name, swap) => typeApp name (if swap then #[args[2]!, args[0]!] else #[args[0]!, args[2]!])
      | none => .node info kind args
  | _, stx => stx

private def contractType (record : Json) : Except String String := do
  let record := match record with
    | .arr #[.str "lun.cell.contract.v1", payload] => payload
    | payload => payload
  record.getObjValAs? String "signature"

private def standardModules : Array Name :=
  #[`Lean, `Linen.System.Cell, `Linen.Control.Observable,
    `Linen.Control.Monad.Effect.Connector, `Linen.Control.Monad.Effect.Error,
    `Linen.Control.Monad.Effect.FileSystem, `Linen.Control.Monad.Effect.HTTP,
    `Linen.Control.Monad.Effect.ObjectStore, `Linen.Control.Monad.Effect.PostgreSQL,
    `Linen.Control.Monad.Effect.Producer, `Linen.Control.Monad.Effect.SecretStore,
    `Linen.Control.Monad.Effect.Trace]

-- Lean loads trusted syntax extensions the same way when it processes a file
-- header. The meta import of Init makes its notation expanders available.
private unsafe def loadStandardImpl : IO Environment := do
  initSearchPath (← findSysroot)
  enableInitializersExecution
  importModules (#[{module := `Init}, {module := `Init, isMeta := true}] ++
    standardModules.map (fun name => {module := name})) {} (loadExts := true)

@[implemented_by loadStandardImpl]
private opaque loadStandard : IO Environment

private def runMeta (env parserEnv : Environment) (action : MetaM String) : IO View := do
  let context : Core.Context := {
    fileName := "<cell signature>"
    fileMap := default
    openDecls := [.simple `Control.Monad.Effect [], .simple `System.Cell []] }
  let (text, state, _) ← action.toIO context {env}
  if state.messages.hasErrors then
    throw (IO.userError ("\n".intercalate (← state.messages.toList.mapM (fun msg => msg.toString : Message → IO String))))
  view parserEnv text

/-- Extract the signature from an authenticated package's type record. With
    `checkedSource`, use the manifest's declaration in the caller's locally
    compiled Lean search path instead; the caller must select the pinned checkout.
    Neither mode runs the Cell worker. -/
def extract (package : Attested) (checkedSource : Bool := false) : IO View := do
  let library ← loadStandard
  if checkedSource then
    let source := package.manifest.revision.source
    let env ← importModules #[{module := source.moduleName}] {}
    let origin := (env.getModuleIdxFor? source.declaration).map (fun i => env.header.moduleNames[i.toNat]!)
    unless origin == some source.moduleName do
      throw (IO.userError s!"no checked declaration '{source.declaration}' in local module '{source.moduleName}'")
    runMeta env library do renderType (← declarationType source.declaration)
  else
    let record ← package.readContract
    let text ← IO.ofExcept ((contractType record).mapError IO.userError)
    unless text.utf8ByteSize ≤ 65536 do throw (IO.userError "signature record exceeds 64 KiB")
    let stx ← IO.ofExcept ((Parser.runParserCategory library `term text).mapError IO.userError)
    unless typeSyntax 512 stx do
      throw (IO.userError "expected a plain Lean type in contract.json; use --checked-source to expand the compiled declaration")
    runMeta library library do
      let (type, _) ← (do
        let type ← Elab.Term.elabType (removeNotation 512 stx)
        Elab.Term.synthesizeSyntheticMVarsNoPostponing
        instantiateMVars type : Elab.Term.TermElabM Expr).run
      renderType type

/-- Export the expanded type of an already checked declaration in a Lean file. -/
elab "#cell_signature " identifier:ident : command => do
  let view ← Elab.Command.liftTermElabM do
    let name ← Elab.realizeGlobalConstNoOverloadWithInfo identifier
    renderType (← declarationType name)
  logInfo view

end System.Cell.SignatureView
