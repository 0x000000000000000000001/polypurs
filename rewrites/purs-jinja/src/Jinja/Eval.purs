module Jinja.Eval
  ( renderCompiled
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Int as Int
import Data.List (List(..))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Number as Number
import Data.String as String
import Data.String.CodeUnits as CU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import Jinja.Ast (BinOp(..), CompiledEnv, CompiledTemplate, Expr(..), Literal(..), MacroDef, Node(..), UnaryOp(..))
import Jinja.Filters (applyFilter, applyFilter0, applyFilter1, applyTest, lookupAttrSingle, toIterableArray)
import Jinja.Value (JVal(..), MacroClosure, dictLookup, escapeHtml, formatPyFloat, isTruthy, mkDict, valCompare, valEq, valToString)
import Partial.Unsafe (unsafePartial)

-- | Immutable lexical scope chain optimized for zero-alloc loop lookups
-- | and pure (closure-free) expression evaluation.
data Scope
  = ScopeRoot (Map String JVal)
  | ScopeBind1 String JVal Scope
  | ScopeBind2 String JVal String JVal Scope
  | ScopeFrame (Array (Tuple String JVal)) Scope

-- | Nominal ADT for read-only render context (eliminates record boxing/unboxing on Go & Rust).
data CallerInfo = CallerInfo (Array String) (Array Node) Scope

data BlockFrame = BlockFrame String Int

data RenderCtx = RenderCtx CompiledEnv CompiledTemplate (List BlockFrame) (Maybe CallerInfo)

ctxAutoescape :: RenderCtx -> Boolean
ctxAutoescape (RenderCtx env _ _ _) = env.autoescape

-- | Render a pre-compiled template by name with a context dictionary.
-- | Writes all output chunks into a single flat STArray String buffer.
renderCompiled :: CompiledEnv -> String -> JVal -> Either String String
renderCompiled env tplName ctxVal =
  case Map.lookup tplName env.templates of
    Nothing -> Left ("Template not found: '" <> tplName <> "'")
    Just tpl ->
      let
        baseGlobals = case ctxVal of
          JDict _ m -> m
          _ -> Map.empty
        initScope =
          if Array.length tpl.macros == 0 then ScopeRoot baseGlobals
          else ScopeFrame (buildInitialMacros tpl.macros) (ScopeRoot baseGlobals)
        ctx0 = RenderCtx env tpl Nil Nothing
      in
        ST.run do
          out <- STArray.new
          errRef <- STRef.new (Nothing :: Maybe String)
          scope1 <-
            if Array.length tpl.preamble == 0 then pure initScope
            else execNodes ctx0 initScope out errRef tpl.preamble
          e1 <- STRef.read errRef
          case e1 of
            Just err -> pure (Left err)
            Nothing -> do
              _ <- execNodes ctx0 scope1 out errRef tpl.rootNodes
              e2 <- STRef.read errRef
              case e2 of
                Just err -> pure (Left err)
                Nothing -> do
                  parts <- STArray.unsafeFreeze out
                  pure (Right (String.joinWith "" parts))

buildInitialMacros :: Array MacroDef -> Array (Tuple String JVal)
buildInitialMacros macros =
  map (\m -> Tuple m.name (JMacro { name: m.name, params: m.params, body: m.body, capturedEnv: [] })) macros

-- ---------------------------------------------------------------------------
-- Pure Lexical Scope Lookup & Binding
-- ---------------------------------------------------------------------------

lookupScope :: String -> Scope -> JVal
lookupScope name = tailRec go
  where
  go = case _ of
    ScopeRoot m -> Done (fromMaybe JUndefined (Map.lookup name m))
    ScopeBind1 k1 v1 parent ->
      if name == k1 then Done v1 else Loop parent
    ScopeBind2 k1 v1 k2 v2 parent ->
      if name == k1 then Done v1
      else if name == k2 then Done v2
      else Loop parent
    ScopeFrame arr parent ->
      case dictLookup name arr of
        Just v -> Done v
        Nothing -> Loop parent

-- ---------------------------------------------------------------------------
-- Statement Execution (Zero-Either ST.for + direct streaming into STArray)
-- ---------------------------------------------------------------------------

execNodes :: forall r. RenderCtx -> Scope -> STArray r String -> STRef r (Maybe String) -> Array Node -> ST r Scope
execNodes ctx scope0 out errRef nodes = do
  let len = Array.length nodes
  if hasScopeMutation nodes then do
    scRef <- STRef.new scope0
    ST.for 0 len \i -> do
      e <- STRef.read errRef
      when (e == Nothing) do
        sc <- STRef.read scRef
        sc' <- execNodeMut ctx sc out errRef (unsafePartial (Array.unsafeIndex nodes i))
        void (STRef.write sc' scRef)
    STRef.read scRef
  else do
    ST.for 0 len \i -> do
      execNodePure ctx scope0 out errRef (unsafePartial (Array.unsafeIndex nodes i))
    pure scope0

hasScopeMutation :: Array Node -> Boolean
hasScopeMutation nodes = tailRec go 0
  where
  len = Array.length nodes
  go i
    | i >= len = Done false
    | otherwise = case unsafePartial (Array.unsafeIndex nodes i) of
        NSet _ _ -> Done true
        NSetBlock _ _ -> Done true
        NMacro _ -> Done true
        NIf branches elseBody ->
          if hasScopeMutation elseBody || Array.any (\(Tuple _ b) -> hasScopeMutation b) branches then Done true
          else Loop (i + 1)
        _ -> Loop (i + 1)

-- | Fast path for statement blocks that do not mutate the current scope (NSet/NMacro).
-- | Compiles to a tight native loop with zero Either/ScopeRef overhead.
execNodePure :: forall r. RenderCtx -> Scope -> STArray r String -> STRef r (Maybe String) -> Node -> ST r Unit
execNodePure ctx scope out errRef = case _ of
  NText s ->
    void (STArray.push s out)

  NOutput (ECall (EVar "super") [] []) ->
    streamSuper ctx scope out errRef

  NOutput (ECall (EVar "caller") argExprs []) ->
    case evalExprArray ctx scope argExprs of
      Left err -> setErr errRef err
      Right args -> streamCaller ctx out errRef args

  NOutput expr@(ECall (EVar fname) argExprs kwExprs) ->
    case lookupScope fname scope of
      JMacro m ->
        case evalExprArray ctx scope argExprs of
          Left err -> setErr errRef err
          Right args ->
            case evalKwArray ctx scope kwExprs of
              Left err -> setErr errRef err
              Right kwargs -> streamMacroCall ctx scope out errRef m args kwargs
      _ ->
        emitChecked (ctxAutoescape ctx) out errRef (evalExpr ctx scope expr)

  NOutput expr ->
    emitChecked (ctxAutoescape ctx) out errRef (evalExpr ctx scope expr)

  NIf branches elseBody ->
    execIfPure ctx scope out errRef branches 0 (Array.length branches) elseBody

  NFor targets iterExpr mbFilter body elseBody ->
    execFor ctx scope out errRef targets iterExpr mbFilter body elseBody

  NBlock bname defaultBody ->
    let
      RenderCtx env tpl bstack caller = ctx
      chain = fromMaybe [ defaultBody ] (Map.lookup bname tpl.blockChains)
      activeBody = fromMaybe defaultBody (Array.index chain 0)
      blockCtx = RenderCtx env tpl (Cons (BlockFrame bname 0) bstack) caller
    in
      void (execNodes blockCtx scope out errRef activeBody)

  NExtends _ ->
    pure unit

  NInclude incName ignoreMissing ->
    execInclude ctx scope out errRef incName ignoreMissing

  NCall calleeExpr paramNames body ->
    execCallStmt ctx scope out errRef calleeExpr paramNames body

  _ ->
    pure unit

execNodeMut :: forall r. RenderCtx -> Scope -> STArray r String -> STRef r (Maybe String) -> Node -> ST r Scope
execNodeMut ctx scope out errRef node = case node of
  NSet targets expr ->
    case evalExpr ctx scope expr of
      JError err -> do
        setErr errRef err
        pure scope
      val -> pure (bindTargets targets val scope)

  NSetBlock target body -> do
    subOut <- STArray.new
    _ <- execNodes ctx scope subOut errRef body
    e <- STRef.read errRef
    case e of
      Just _ -> pure scope
      Nothing -> do
        parts <- STArray.unsafeFreeze subOut
        let s = String.joinWith "" parts
        let v = if ctxAutoescape ctx then JMarkup s else JString s
        pure (ScopeBind1 target v scope)

  NMacro mdef ->
    let macroVal = JMacro { name: mdef.name, params: mdef.params, body: mdef.body, capturedEnv: [] }
    in pure (ScopeBind1 mdef.name macroVal scope)

  NIf branches elseBody ->
    execIfMut ctx scope out errRef branches 0 (Array.length branches) elseBody

  _ -> do
    execNodePure ctx scope out errRef node
    pure scope

setErr :: forall r. STRef r (Maybe String) -> String -> ST r Unit
setErr errRef msg = do
  cur <- STRef.read errRef
  when (cur == Nothing) (void (STRef.write (Just msg) errRef))

emitChecked :: forall r. Boolean -> STArray r String -> STRef r (Maybe String) -> JVal -> ST r Unit
emitChecked autoescape out errRef = case _ of
  JError err -> setErr errRef err
  JUndefined -> pure unit
  JMarkup s -> void (STArray.push s out)
  JInt n -> void (STArray.push (show n) out)
  JFloat f -> void (STArray.push (formatPyFloat f) out)
  JBool true -> void (STArray.push "True" out)
  JBool false -> void (STArray.push "False" out)
  JNull -> void (STArray.push "None" out)
  JString s ->
    void (STArray.push (if autoescape then escapeHtml s else s) out)
  other ->
    let s = valToString other
    in void (STArray.push (if autoescape then escapeHtml s else s) out)

execIfPure
  :: forall r
   . RenderCtx
  -> Scope
  -> STArray r String
  -> STRef r (Maybe String)
  -> Array (Tuple Expr (Array Node))
  -> Int
  -> Int
  -> Array Node
  -> ST r Unit
execIfPure ctx scope out errRef branches idx len elseBody
  | idx >= len = void (execNodes ctx scope out errRef elseBody)
  | otherwise =
      let Tuple cond body = unsafePartial (Array.unsafeIndex branches idx)
      in case evalExpr ctx scope cond of
        JError err -> setErr errRef err
        val ->
          if isTruthy val then void (execNodes ctx scope out errRef body)
          else execIfPure ctx scope out errRef branches (idx + 1) len elseBody

execIfMut
  :: forall r
   . RenderCtx
  -> Scope
  -> STArray r String
  -> STRef r (Maybe String)
  -> Array (Tuple Expr (Array Node))
  -> Int
  -> Int
  -> Array Node
  -> ST r Scope
execIfMut ctx scope out errRef branches idx len elseBody
  | idx >= len = execNodes ctx scope out errRef elseBody
  | otherwise =
      let Tuple cond body = unsafePartial (Array.unsafeIndex branches idx)
      in case evalExpr ctx scope cond of
        JError err -> do
          setErr errRef err
          pure scope
        val ->
          if isTruthy val then execNodes ctx scope out errRef body
          else execIfMut ctx scope out errRef branches (idx + 1) len elseBody

execFor
  :: forall r
   . RenderCtx
  -> Scope
  -> STArray r String
  -> STRef r (Maybe String)
  -> Array String
  -> Expr
  -> Maybe Expr
  -> Array Node
  -> Array Node
  -> ST r Unit
execFor ctx scope out errRef targets iterExpr mbFilter body elseBody =
  case evalExpr ctx scope iterExpr of
    JError err -> setErr errRef err
    iterVal ->
      let
        rawItems = toIterableArray iterVal
        filteredRes = case mbFilter of
          Nothing -> Right rawItems
          Just condExpr -> filterLoopItems ctx scope targets condExpr rawItems
      in
        case filteredRes of
          Left err -> setErr errRef err
          Right items ->
            let len = Array.length items
            in
              if len == 0 then
                void (execNodes ctx scope out errRef elseBody)
              else
                let
                  singleTarget = Array.length targets == 1
                  t0 = if singleTarget then unsafePartial (Array.unsafeIndex targets 0) else ""
                  bodyMutates = hasScopeMutation body
                in
                  if not bodyMutates then
                    ST.for 0 len \i -> do
                      let item = unsafePartial (Array.unsafeIndex items i)
                      let loopObj = JLoop { index0: i, length: len, items }
                      let
                        iterScope =
                          if singleTarget then ScopeBind2 t0 item "loop" loopObj scope
                          else ScopeBind1 "loop" loopObj (bindTargets targets item scope)
                      let blen = Array.length body
                      ST.for 0 blen \j ->
                        execNodePure ctx iterScope out errRef (unsafePartial (Array.unsafeIndex body j))
                  else
                    ST.for 0 len \i -> do
                      e <- STRef.read errRef
                      when (e == Nothing) do
                        let item = unsafePartial (Array.unsafeIndex items i)
                        let loopObj = JLoop { index0: i, length: len, items }
                        let
                          iterScope =
                            if singleTarget then ScopeBind2 t0 item "loop" loopObj scope
                            else ScopeBind1 "loop" loopObj (bindTargets targets item scope)
                        void (execNodes ctx iterScope out errRef body)

execInclude :: forall r. RenderCtx -> Scope -> STArray r String -> STRef r (Maybe String) -> String -> Boolean -> ST r Unit
execInclude (RenderCtx env _ _ caller) scope out errRef incName ignoreMissing =
  case Map.lookup incName env.templates of
    Nothing ->
      unless ignoreMissing (setErr errRef ("Included template not found: '" <> incName <> "'"))
    Just incTpl ->
      let
        incScope =
          if Array.length incTpl.macros == 0 then scope
          else ScopeFrame (buildInitialMacros incTpl.macros) scope
        incCtx = RenderCtx env incTpl Nil caller
      in
        void (execNodes incCtx incScope out errRef incTpl.rootNodes)

execCallStmt :: forall r. RenderCtx -> Scope -> STArray r String -> STRef r (Maybe String) -> Expr -> Array String -> Array Node -> ST r Unit
execCallStmt (RenderCtx env tpl bstack _) scope out errRef calleeExpr paramNames body =
  let
    callCtx = RenderCtx env tpl bstack (Just (CallerInfo paramNames body scope))
  in case calleeExpr of
    ECall (EVar fname) argExprs kwExprs ->
      case lookupScope fname scope of
        JMacro m ->
          case evalExprArray callCtx scope argExprs of
            Left err -> setErr errRef err
            Right args ->
              case evalKwArray callCtx scope kwExprs of
                Left err -> setErr errRef err
                Right kwargs -> streamMacroCall callCtx scope out errRef m args kwargs
        _ ->
          emitChecked env.autoescape out errRef (evalExpr callCtx scope calleeExpr)
    _ ->
      emitChecked env.autoescape out errRef (evalExpr callCtx scope calleeExpr)

filterLoopItems :: RenderCtx -> Scope -> Array String -> Expr -> Array JVal -> Either String (Array JVal)
filterLoopItems ctx scope targets condExpr rawItems =
  let len = Array.length rawItems
  in
    ST.run do
      out <- STArray.new
      errRef <- STRef.new (Nothing :: Maybe String)
      ST.for 0 len \i -> do
        e <- STRef.read errRef
        when (e == Nothing) do
          let item = unsafePartial (Array.unsafeIndex rawItems i)
          let filtScope = bindTargets targets item scope
          case evalExpr ctx filtScope condExpr of
            JError err -> void (STRef.write (Just err) errRef)
            v -> when (isTruthy v) (void (STArray.push item out))
      e <- STRef.read errRef
      case e of
        Just err -> pure (Left err)
        Nothing -> Right <$> STArray.unsafeFreeze out

bindTargets :: Array String -> JVal -> Scope -> Scope
bindTargets targets val sc =
  let tlen = Array.length targets
  in
    if tlen == 1 then
      ScopeBind1 (unsafePartial (Array.unsafeIndex targets 0)) val sc
    else if tlen == 2 then
      let
        vals = toIterableArray val
        v0 = fromMaybe JUndefined (Array.index vals 0)
        v1 = fromMaybe JUndefined (Array.index vals 1)
      in
        ScopeBind2 (unsafePartial (Array.unsafeIndex targets 0)) v0 (unsafePartial (Array.unsafeIndex targets 1)) v1 sc
    else
      let vals = toIterableArray val
      in
        ScopeFrame
          (Array.mapWithIndex (\i name -> Tuple name (fromMaybe JUndefined (Array.index vals i))) targets)
          sc

-- ---------------------------------------------------------------------------
-- Direct Streaming Helpers (super, caller, macros)
-- ---------------------------------------------------------------------------

streamSuper :: forall r. RenderCtx -> Scope -> STArray r String -> STRef r (Maybe String) -> ST r Unit
streamSuper (RenderCtx env tpl bstack caller) scope out errRef = case bstack of
  Nil -> setErr errRef "super() called outside of a block"
  Cons (BlockFrame bname depth) rest ->
    case Map.lookup bname tpl.blockChains of
      Nothing -> pure unit
      Just chain ->
        let nextDepth = depth + 1
        in case Array.index chain nextDepth of
          Nothing -> pure unit
          Just parentBody ->
            let superCtx = RenderCtx env tpl (Cons (BlockFrame bname nextDepth) rest) caller
            in void (execNodes superCtx scope out errRef parentBody)

streamCaller :: forall r. RenderCtx -> STArray r String -> STRef r (Maybe String) -> Array JVal -> ST r Unit
streamCaller (RenderCtx env tpl bstack mbCaller) out errRef args = case mbCaller of
  Nothing -> setErr errRef "caller() invoked without an active {% call %} block"
  Just (CallerInfo paramNames body capturedScope) ->
    let
      plen = Array.length paramNames
      callerScope =
        if plen == 0 then capturedScope
        else if plen == 1 then
          ScopeBind1
            (unsafePartial (Array.unsafeIndex paramNames 0))
            (fromMaybe JUndefined (Array.index args 0))
            capturedScope
        else if plen == 2 then
          ScopeBind2
            (unsafePartial (Array.unsafeIndex paramNames 0))
            (fromMaybe JUndefined (Array.index args 0))
            (unsafePartial (Array.unsafeIndex paramNames 1))
            (fromMaybe JUndefined (Array.index args 1))
            capturedScope
        else
          ScopeFrame
            (Array.mapWithIndex (\i pname -> Tuple pname (fromMaybe JUndefined (Array.index args i))) paramNames)
            capturedScope
      callerCtx = RenderCtx env tpl bstack Nothing
    in
      void (execNodes callerCtx callerScope out errRef body)

streamMacroCall
  :: forall r
   . RenderCtx
  -> Scope
  -> STArray r String
  -> STRef r (Maybe String)
  -> MacroClosure
  -> Array JVal
  -> Array (Tuple String JVal)
  -> ST r Unit
streamMacroCall ctx scope out errRef m args kwargs =
  case bindMacroScope ctx scope m.params args kwargs of
    Left err -> setErr errRef err
    Right mScope -> void (execNodes ctx mScope out errRef m.body)

bindMacroScope
  :: RenderCtx
  -> Scope
  -> Array (Tuple String (Maybe Expr))
  -> Array JVal
  -> Array (Tuple String JVal)
  -> Either String Scope
bindMacroScope ctx scope params args kwargs =
  let plen = Array.length params
  in
    if plen == 0 then Right scope
    else if plen == 1 && Array.null kwargs then do
      let Tuple p0 d0 = unsafePartial (Array.unsafeIndex params 0)
      v0 <- resolveMacroArg ctx scope args kwargs 0 p0 d0
      Right (ScopeBind1 p0 v0 scope)
    else if plen == 2 && Array.null kwargs then do
      let Tuple p0 d0 = unsafePartial (Array.unsafeIndex params 0)
      let Tuple p1 d1 = unsafePartial (Array.unsafeIndex params 1)
      v0 <- resolveMacroArg ctx scope args kwargs 0 p0 d0
      v1 <- resolveMacroArg ctx scope args kwargs 1 p1 d1
      Right (ScopeBind2 p0 v0 p1 v1 scope)
    else
      ST.run do
        arr <- STArray.new
        errRef <- STRef.new (Nothing :: Maybe String)
        ST.for 0 plen \i -> do
          e <- STRef.read errRef
          when (e == Nothing) do
            let Tuple pname mbDef = unsafePartial (Array.unsafeIndex params i)
            case resolveMacroArg ctx scope args kwargs i pname mbDef of
              Left err -> void (STRef.write (Just err) errRef)
              Right v -> void (STArray.push (Tuple pname v) arr)
        e <- STRef.read errRef
        case e of
          Just err -> pure (Left err)
          Nothing -> (\ps -> Right (ScopeFrame ps scope)) <$> STArray.unsafeFreeze arr

resolveMacroArg
  :: RenderCtx
  -> Scope
  -> Array JVal
  -> Array (Tuple String JVal)
  -> Int
  -> String
  -> Maybe Expr
  -> Either String JVal
resolveMacroArg ctx scope args kwargs idx pname mbDef =
  case if Array.null kwargs then Nothing else dictLookup pname kwargs of
    Just kv -> Right kv
    Nothing -> case Array.index args idx of
      Just av -> Right av
      Nothing -> case mbDef of
        Nothing -> Right JUndefined
        Just defExpr -> case evalExpr ctx scope defExpr of
          JError err -> Left err
          v -> Right v

-- ---------------------------------------------------------------------------
-- Pure Expression Evaluation (Returns JVal directly; ZERO Either boxing!)
-- ---------------------------------------------------------------------------

evalExpr :: RenderCtx -> Scope -> Expr -> JVal
evalExpr ctx scope = case _ of
  ELit lit -> evalLit lit

  EVar name -> lookupScope name scope

  -- Fast path for single-hop variable attribute lookup (e.g. p.sku, loop.index)
  EAttr (EVar vname) attr ->
    lookupAttrSingle attr (lookupScope vname scope)

  EAttr target attr ->
    case evalExpr ctx scope target of
      err@(JError _) -> err
      tv -> lookupAttrSingle attr tv

  -- Fast paths for 0-arg and 1-arg positional filters (zero Array allocations)
  EFilter target fname argExprs kwExprs ->
    case evalExpr ctx scope target of
      err@(JError _) -> err
      tv ->
        if Array.null kwExprs then
          case Array.length argExprs of
            0 -> applyFilter0 (ctxAutoescape ctx) fname tv
            1 -> case evalExpr ctx scope (unsafePartial (Array.unsafeIndex argExprs 0)) of
              err@(JError _) -> err
              a0 -> applyFilter1 (ctxAutoescape ctx) fname tv a0
            _ -> evalFilterGeneral ctx scope tv fname argExprs kwExprs
        else
          evalFilterGeneral ctx scope tv fname argExprs kwExprs

  EList exprs ->
    case evalExprArray ctx scope exprs of
      Left err -> JError err
      Right xs -> JList xs

  EDict pairs ->
    let len = Array.length pairs
    in
      if len == 0 then JDict [] Map.empty
      else
        ST.run do
          out <- STArray.new
          errRef <- STRef.new (Nothing :: Maybe String)
          ST.for 0 len \i -> do
            e <- STRef.read errRef
            when (e == Nothing) do
              let Tuple ke ve = unsafePartial (Array.unsafeIndex pairs i)
              case evalExpr ctx scope ke of
                JError err -> void (STRef.write (Just err) errRef)
                kv -> case evalExpr ctx scope ve of
                  JError err -> void (STRef.write (Just err) errRef)
                  vv -> void (STArray.push (Tuple (valToString kv) vv) out)
          e <- STRef.read errRef
          case e of
            Just err -> pure (JError err)
            Nothing -> mkDict <$> STArray.unsafeFreeze out

  ESubscript target idxExpr ->
    case evalExpr ctx scope target of
      err@(JError _) -> err
      tv -> case evalExpr ctx scope idxExpr of
        err@(JError _) -> err
        iv -> evalSubscript tv iv

  ESlice target mbStart mbStop mbStep ->
    case evalExpr ctx scope target of
      err@(JError _) -> err
      tv ->
        case evalMaybeExpr ctx scope mbStart, evalMaybeExpr ctx scope mbStop, evalMaybeExpr ctx scope mbStep of
          Left err, _, _ -> JError err
          _, Left err, _ -> JError err
          _, _, Left err -> JError err
          Right sv, Right ev, Right stv -> evalSlice tv sv ev stv

  EUnary op e ->
    case evalExpr ctx scope e of
      err@(JError _) -> err
      v -> evalUnary op v

  EBin BAnd lhs rhs ->
    case evalExpr ctx scope lhs of
      err@(JError _) -> err
      lv -> if not (isTruthy lv) then lv else evalExpr ctx scope rhs

  EBin BOr lhs rhs ->
    case evalExpr ctx scope lhs of
      err@(JError _) -> err
      lv -> if isTruthy lv then lv else evalExpr ctx scope rhs

  EBin op lhs rhs ->
    case evalExpr ctx scope lhs of
      err@(JError _) -> err
      lv -> case evalExpr ctx scope rhs of
        err@(JError _) -> err
        rv -> evalBin op lv rv

  ETernary thenExpr condExpr mbElse ->
    case evalExpr ctx scope condExpr of
      err@(JError _) -> err
      cv ->
        if isTruthy cv then evalExpr ctx scope thenExpr
        else case mbElse of
          Just elseExpr -> evalExpr ctx scope elseExpr
          Nothing -> JUndefined

  ETest target tname negated argExprs kwExprs ->
    case evalExpr ctx scope target of
      err@(JError _) -> err
      tv ->
        case evalExprArray ctx scope argExprs of
          Left err -> JError err
          Right args ->
            case evalKwArray ctx scope kwExprs of
              Left err -> JError err
              Right kwargs ->
                case applyTest tname tv args kwargs of
                  Left err -> JError err
                  Right b -> JBool (if negated then not b else b)

  ECall calleeExpr argExprs kwExprs ->
    evalCall ctx scope calleeExpr argExprs kwExprs

evalFilterGeneral :: RenderCtx -> Scope -> JVal -> String -> Array Expr -> Array (Tuple String Expr) -> JVal
evalFilterGeneral ctx scope tv fname argExprs kwExprs =
  case evalExprArray ctx scope argExprs of
    Left err -> JError err
    Right args ->
      case evalKwArray ctx scope kwExprs of
        Left err -> JError err
        Right kwargs ->
          case applyFilter (ctxAutoescape ctx) fname tv args kwargs of
            Left err -> JError err
            Right v -> v

evalLit :: Literal -> JVal
evalLit = case _ of
  LNull -> JNull
  LBool b -> JBool b
  LInt n -> JInt n
  LFloat f -> JFloat f
  LString s -> JString s

evalMaybeExpr :: RenderCtx -> Scope -> Maybe Expr -> Either String (Maybe JVal)
evalMaybeExpr _ _ Nothing = Right Nothing
evalMaybeExpr ctx scope (Just e) = case evalExpr ctx scope e of
  JError err -> Left err
  v -> Right (Just v)

evalExprArray :: RenderCtx -> Scope -> Array Expr -> Either String (Array JVal)
evalExprArray ctx scope exprs =
  case Array.length exprs of
    0 -> Right []
    1 -> case evalExpr ctx scope (unsafePartial (Array.unsafeIndex exprs 0)) of
      JError err -> Left err
      v0 -> Right [ v0 ]
    2 -> case evalExpr ctx scope (unsafePartial (Array.unsafeIndex exprs 0)) of
      JError err -> Left err
      v0 -> case evalExpr ctx scope (unsafePartial (Array.unsafeIndex exprs 1)) of
        JError err -> Left err
        v1 -> Right [ v0, v1 ]
    len ->
      ST.run do
        out <- STArray.new
        errRef <- STRef.new (Nothing :: Maybe String)
        ST.for 0 len \i -> do
          e <- STRef.read errRef
          when (e == Nothing) do
            case evalExpr ctx scope (unsafePartial (Array.unsafeIndex exprs i)) of
              JError err -> void (STRef.write (Just err) errRef)
              v -> void (STArray.push v out)
        e <- STRef.read errRef
        case e of
          Just err -> pure (Left err)
          Nothing -> Right <$> STArray.unsafeFreeze out

evalKwArray :: RenderCtx -> Scope -> Array (Tuple String Expr) -> Either String (Array (Tuple String JVal))
evalKwArray ctx scope pairs =
  case Array.length pairs of
    0 -> Right []
    1 ->
      let Tuple k0 e0 = unsafePartial (Array.unsafeIndex pairs 0)
      in case evalExpr ctx scope e0 of
        JError err -> Left err
        v0 -> Right [ Tuple k0 v0 ]
    len ->
      ST.run do
        out <- STArray.new
        errRef <- STRef.new (Nothing :: Maybe String)
        ST.for 0 len \i -> do
          e <- STRef.read errRef
          when (e == Nothing) do
            let Tuple k e0 = unsafePartial (Array.unsafeIndex pairs i)
            case evalExpr ctx scope e0 of
              JError err -> void (STRef.write (Just err) errRef)
              v -> void (STArray.push (Tuple k v) out)
        e <- STRef.read errRef
        case e of
          Just err -> pure (Left err)
          Nothing -> Right <$> STArray.unsafeFreeze out

-- ---------------------------------------------------------------------------
-- Calls inside expressions (super, caller, range, dict, macros, methods)
-- ---------------------------------------------------------------------------

evalCall :: RenderCtx -> Scope -> Expr -> Array Expr -> Array (Tuple String Expr) -> JVal
evalCall ctx scope calleeExpr argExprs kwExprs = case calleeExpr of
  EVar "super" ->
    captureStream ctx (\out errRef -> streamSuper ctx scope out errRef)
  EVar "caller" ->
    case evalExprArray ctx scope argExprs of
      Left err -> JError err
      Right args -> captureStream ctx (\out errRef -> streamCaller ctx out errRef args)
  EVar "range" ->
    case evalExprArray ctx scope argExprs of
      Left err -> JError err
      Right args -> evalRange args
  EVar "dict" ->
    case evalKwArray ctx scope kwExprs of
      Left err -> JError err
      Right kwargs -> mkDict kwargs
  EVar "cycler" ->
    case evalExprArray ctx scope argExprs of
      Left err -> JError err
      Right args -> JList args
  EAttr objExpr methodName ->
    case evalExpr ctx scope objExpr of
      err@(JError _) -> err
      objVal ->
        case evalExprArray ctx scope argExprs of
          Left err -> JError err
          Right args ->
            case evalKwArray ctx scope kwExprs of
              Left err -> JError err
              Right kwargs -> evalMethodCall objVal methodName args kwargs
  _ ->
    case evalExpr ctx scope calleeExpr of
      err@(JError _) -> err
      JMacro m ->
        case evalExprArray ctx scope argExprs of
          Left err -> JError err
          Right args ->
            case evalKwArray ctx scope kwExprs of
              Left err -> JError err
              Right kwargs -> captureStream ctx (\out errRef -> streamMacroCall ctx scope out errRef m args kwargs)
      _ -> JError "Attempted to call non-callable value"

captureStream :: RenderCtx -> (forall r. STArray r String -> STRef r (Maybe String) -> ST r Unit) -> JVal
captureStream ctx action =
  ST.run do
    subOut <- STArray.new
    errRef <- STRef.new (Nothing :: Maybe String)
    action subOut errRef
    e <- STRef.read errRef
    case e of
      Just err -> pure (JError err)
      Nothing -> do
        parts <- STArray.unsafeFreeze subOut
        let s = String.joinWith "" parts
        pure (if ctxAutoescape ctx then JMarkup s else JString s)

evalRange :: Array JVal -> JVal
evalRange args =
  let
    toInt v = case v of
      JInt n -> n
      JFloat f -> Int.floor f
      _ -> 0
    params = case Array.length args of
      1 -> { start: 0, stop: toInt (unsafePartial (Array.unsafeIndex args 0)), step: 1 }
      2 -> { start: toInt (unsafePartial (Array.unsafeIndex args 0)), stop: toInt (unsafePartial (Array.unsafeIndex args 1)), step: 1 }
      _ ->
        { start: toInt (fromMaybe (JInt 0) (Array.index args 0))
        , stop: toInt (fromMaybe (JInt 0) (Array.index args 1))
        , step: toInt (fromMaybe (JInt 1) (Array.index args 2))
        }
  in
    if params.step == 0 then JError "range() step argument must not be zero"
    else
      JList (ST.run do
        arr <- STArray.new
        curRef <- STRef.new params.start
        ST.while
          ( do
              c <- STRef.read curRef
              pure (if params.step > 0 then c < params.stop else c > params.stop)
          )
          do
            c <- STRef.read curRef
            _ <- STArray.push (JInt c) arr
            void (STRef.write (c + params.step) curRef)
        STArray.unsafeFreeze arr)

evalMethodCall :: JVal -> String -> Array JVal -> Array (Tuple String JVal) -> JVal
evalMethodCall obj method args _kwargs = case obj of
  JLoop l -> case method of
    "cycle" ->
      let n = Array.length args
      in
        if n == 0 then JUndefined
        else unsafePartial (Array.unsafeIndex args (l.index0 `mod` n))
    _ -> JError ("Unknown loop method: '" <> method <> "'")

  JDict ps m -> case method of
    "items" -> JList (map (\(Tuple k v) -> JList [ JString k, v ]) ps)
    "keys" -> JList (map (\(Tuple k _) -> JString k) ps)
    "values" -> JList (map (\(Tuple _ v) -> v) ps)
    "get" ->
      let
        key = fromMaybe "" (map valToString (Array.index args 0))
        defVal = fromMaybe JNull (Array.index args 1)
      in fromMaybe defVal (Map.lookup key m)
    _ -> JError ("Unknown dict method: '" <> method <> "'")

  JString s -> evalStrMethod s method args
  JMarkup s -> evalStrMethod s method args

  JList xs -> case method of
    "count" -> case Array.index args 0 of
      Nothing -> JInt 0
      Just target -> JInt (Array.length (Array.filter (valEq target) xs))
    _ -> JError ("Unknown list method: '" <> method <> "'")

  _ -> JError ("Method '" <> method <> "' not supported on value")

evalStrMethod :: String -> String -> Array JVal -> JVal
evalStrMethod s method args = case method of
  "upper" -> JString (String.toUpper s)
  "lower" -> JString (String.toLower s)
  "strip" -> JString (String.trim s)
  "startswith" -> case Array.index args 0 of
    Just p ->
      let pref = valToString p
      in JBool (CU.take (CU.length pref) s == pref)
    Nothing -> JBool false
  "endswith" -> case Array.index args 0 of
    Just p ->
      let
        suf = valToString p
        sl = CU.length s
        pl = CU.length suf
      in JBool (pl <= sl && CU.slice (sl - pl) sl s == suf)
    Nothing -> JBool false
  "split" -> case Array.index args 0 of
    Nothing -> JList (map JString (Array.filter (_ /= "") (String.split (Pattern " ") (String.trim s))))
    Just sep -> JList (map JString (String.split (Pattern (valToString sep)) s))
  "replace" ->
    let
      oldS = fromMaybe "" (map valToString (Array.index args 0))
      newS = fromMaybe "" (map valToString (Array.index args 1))
    in JString (String.replaceAll (Pattern oldS) (Replacement newS) s)
  "join" -> case Array.index args 0 of
    Just iterVal -> JString (String.joinWith s (map valToString (toIterableArray iterVal)))
    Nothing -> JString ""
  _ -> JError ("Unknown string method: '" <> method <> "'")

-- ---------------------------------------------------------------------------
-- Subscript, Slicing, and Operators
-- ---------------------------------------------------------------------------

evalSubscript :: JVal -> JVal -> JVal
evalSubscript target idx = case target of
  JList xs -> case idx of
    JInt n ->
      let
        len = Array.length xs
        i = if n < 0 then len + n else n
      in
        if i >= 0 && i < len then unsafePartial (Array.unsafeIndex xs i)
        else JUndefined
    _ -> JUndefined
  JDict _ m ->
    fromMaybe JUndefined (Map.lookup (valToString idx) m)
  JString s -> case idx of
    JInt n ->
      let
        len = CU.length s
        i = if n < 0 then len + n else n
      in
        if i >= 0 && i < len then JString (CU.slice i (i + 1) s)
        else JUndefined
    _ -> JUndefined
  JMarkup s -> case idx of
    JInt n ->
      let
        len = CU.length s
        i = if n < 0 then len + n else n
      in
        if i >= 0 && i < len then JMarkup (CU.slice i (i + 1) s)
        else JUndefined
    _ -> JUndefined
  _ -> JUndefined

evalSlice :: JVal -> Maybe JVal -> Maybe JVal -> Maybe JVal -> JVal
evalSlice target mbStart mbStop mbStep =
  let
    step = case mbStep of
      Just (JInt st) -> if st == 0 then 1 else st
      _ -> 1
    extractInt = case _ of
      Just (JInt n) -> Just n
      _ -> Nothing
  in
    case target of
      JList xs -> JList (sliceArray xs (extractInt mbStart) (extractInt mbStop) step)
      JString s -> JString (CU.fromCharArray (sliceArray (CU.toCharArray s) (extractInt mbStart) (extractInt mbStop) step))
      JMarkup s -> JMarkup (CU.fromCharArray (sliceArray (CU.toCharArray s) (extractInt mbStart) (extractInt mbStop) step))
      _ -> JUndefined

sliceArray :: forall a. Array a -> Maybe Int -> Maybe Int -> Int -> Array a
sliceArray xs mbStart mbStop step =
  let
    len = Array.length xs
    clamp lo hi v = max lo (min hi v)
    resolveIdx defVal = case _ of
      Nothing -> defVal
      Just n -> if n < 0 then len + n else n
  in
    if step > 0 then
      let
        start = clamp 0 len (resolveIdx 0 mbStart)
        stop = clamp 0 len (resolveIdx len mbStop)
      in
        if step == 1 then Array.slice start stop xs
        else ST.run do
          out <- STArray.new
          iRef <- STRef.new start
          ST.while ((\i -> i < stop) <$> STRef.read iRef) do
            i <- STRef.read iRef
            _ <- STArray.push (unsafePartial (Array.unsafeIndex xs i)) out
            void (STRef.write (i + step) iRef)
          STArray.unsafeFreeze out
    else
      let
        start = clamp (-1) (len - 1) (resolveIdx (len - 1) mbStart)
        stop = clamp (-1) (len - 1) (resolveIdx (-1) mbStop)
      in
        ST.run do
          out <- STArray.new
          iRef <- STRef.new start
          ST.while ((\i -> i > stop) <$> STRef.read iRef) do
            i <- STRef.read iRef
            _ <- STArray.push (unsafePartial (Array.unsafeIndex xs i)) out
            void (STRef.write (i + step) iRef)
          STArray.unsafeFreeze out

evalUnary :: UnaryOp -> JVal -> JVal
evalUnary op v = case op of
  UNot -> JBool (not (isTruthy v))
  UNeg -> case v of
    JInt n -> JInt (negate n)
    JFloat f -> JFloat (negate f)
    JBool true -> JInt (-1)
    JBool false -> JInt 0
    _ -> JError "Unary '-' requires a numeric operand"
  UPos -> case v of
    JInt n -> JInt n
    JFloat f -> JFloat f
    JBool true -> JInt 1
    JBool false -> JInt 0
    _ -> JError "Unary '+' requires a numeric operand"

toNum :: JVal -> Maybe Number
toNum = case _ of
  JInt n -> Just (Int.toNumber n)
  JFloat f -> Just f
  JBool true -> Just 1.0
  JBool false -> Just 0.0
  _ -> Nothing

evalBin :: BinOp -> JVal -> JVal -> JVal
evalBin op a b = case op of
  BConcat -> JString (valToString a <> valToString b)
  BEq -> JBool (valEq a b)
  BNe -> JBool (not (valEq a b))
  BLt -> JBool (valCompare a b == LT)
  BLe -> JBool (valCompare a b /= GT)
  BGt -> JBool (valCompare a b == GT)
  BGe -> JBool (valCompare a b /= LT)
  BIn -> JBool (evalIn a b)
  BNotIn -> JBool (not (evalIn a b))
  BAdd -> case a, b of
    JInt x, JInt y -> JInt (x + y)
    JString x, JString y -> JString (x <> y)
    JMarkup x, JMarkup y -> JMarkup (x <> y)
    JString x, JMarkup y -> JMarkup (escapeHtml x <> y)
    JMarkup x, JString y -> JMarkup (x <> escapeHtml y)
    JList xs, JList ys -> JList (xs <> ys)
    _, _ -> case toNum a, toNum b of
      Just x, Just y -> JFloat (x + y)
      _, _ -> JError "Unsupported operand types for '+'"
  BSub -> case a, b of
    JInt x, JInt y -> JInt (x - y)
    _, _ -> case toNum a, toNum b of
      Just x, Just y -> JFloat (x - y)
      _, _ -> JError "Unsupported operand types for '-'"
  BMul -> case a, b of
    JInt x, JInt y -> JInt (x * y)
    JString s, JInt n -> JString (repeatStr n s)
    JInt n, JString s -> JString (repeatStr n s)
    JMarkup s, JInt n -> JMarkup (repeatStr n s)
    JInt n, JMarkup s -> JMarkup (repeatStr n s)
    JList xs, JInt n -> JList (repeatList n xs)
    JInt n, JList xs -> JList (repeatList n xs)
    _, _ -> case toNum a, toNum b of
      Just x, Just y -> JFloat (x * y)
      _, _ -> JError "Unsupported operand types for '*'"
  BDiv -> case toNum a, toNum b of
    Just x, Just y ->
      if y == 0.0 then JError "Division by zero"
      else JFloat (x / y)
    _, _ -> JError "Unsupported operand types for '/'"
  BFloorDiv -> case a, b of
    JInt x, JInt y ->
      if y == 0 then JError "Integer floor division by zero"
      else JInt (pyFloorDiv x y)
    _, _ -> case toNum a, toNum b of
      Just x, Just y ->
        if y == 0.0 then JError "Floor division by zero"
        else JFloat (Number.floor (x / y))
      _, _ -> JError "Unsupported operand types for '//'"
  BMod -> case a, b of
    JInt x, JInt y ->
      if y == 0 then JError "Integer modulo by zero"
      else JInt (pyMod x y)
    _, _ -> case toNum a, toNum b of
      Just x, Just y ->
        if y == 0.0 then JError "Float modulo by zero"
        else JFloat (x - Number.floor (x / y) * y)
      _, _ -> JError "Unsupported operand types for '%'"
  BPow -> case a, b of
    JInt x, JInt y | y >= 0 ->
      let p = Number.pow (Int.toNumber x) (Int.toNumber y)
      in case Int.fromNumber p of
        Just n -> JInt n
        Nothing -> JFloat p
    _, _ -> case toNum a, toNum b of
      Just x, Just y -> JFloat (Number.pow x y)
      _, _ -> JError "Unsupported operand types for '**'"
  BAnd -> if isTruthy a then b else a
  BOr -> if isTruthy a then a else b

-- | Python floor division (rounds toward -Infinity, e.g. -7 // 2 == -4).
pyFloorDiv :: Int -> Int -> Int
pyFloorDiv x y = Int.floor (Int.toNumber x / Int.toNumber y)

-- | Python modulo (result has sign of divisor y, e.g. -7 % 2 == 1).
pyMod :: Int -> Int -> Int
pyMod x y = x - pyFloorDiv x y * y

evalIn :: JVal -> JVal -> Boolean
evalIn needle = case _ of
  JList xs -> Array.any (valEq needle) xs
  JDict _ m -> Map.member (valToString needle) m
  JString hay -> isJust (CU.indexOf (Pattern (valToString needle)) hay)
  JMarkup hay -> isJust (CU.indexOf (Pattern (valToString needle)) hay)
  _ -> false

repeatStr :: Int -> String -> String
repeatStr n s
  | n <= 0 = ""
  | n == 1 = s
  | otherwise =
      ST.run do
        arr <- STArray.new
        ST.for 0 n \_ -> void (STArray.push s arr)
        parts <- STArray.unsafeFreeze arr
        pure (String.joinWith "" parts)

repeatList :: Int -> Array JVal -> Array JVal
repeatList n xs
  | n <= 0 = []
  | n == 1 = xs
  | otherwise =
      let len = Array.length xs
      in
        ST.run do
          arr <- STArray.new
          ST.for 0 n \_ ->
            ST.for 0 len \i ->
              void (STArray.push (unsafePartial (Array.unsafeIndex xs i)) arr)
          STArray.unsafeFreeze arr
