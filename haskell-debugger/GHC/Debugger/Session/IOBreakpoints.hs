{-# LANGUAGE TupleSections #-}

-- | A Core plugin that makes a breakpoint on an IO action stop each time the
-- action runs, and not only the first time the action is evaluated (#363).
--
-- A breakpoint fires when its expression is evaluated. An IO action such as
-- the argument of @forever@ is a shared thunk: it is evaluated once and then
-- run many times. So we eta-expand every IO expression with a breakpoint:
--
-- @tick e@  becomes  @IO (\\s -> let act = tick e in unIO act s)@
--
-- The breakpoint is then under a lambda, and each run evaluates it again.
-- The cost is lost sharing of IO thunks, the same as with GHC's state hack.
module GHC.Debugger.Session.IOBreakpoints
  ( ioBreakpointsPlugin
  ) where

#if MIN_VERSION_ghc(10,1,0)
import GHC.Builtin.KnownKeys (ioTyConKey)
import GHC.Builtin.WiredIn.Prim (realWorldStatePrimTy)
#else
import GHC.Builtin.Names (ioTyConKey)
import GHC.Builtin.Types.Prim (realWorldStatePrimTy)
#endif
import GHC.Fingerprint (fingerprintString)
import GHC.Plugins
import GHC.Types.Tickish (GenTickish (..))
import GHC.Types.Unique (hasKey)

ioBreakpointsPlugin :: Plugin
ioBreakpointsPlugin = defaultPlugin
  { installCoreToDos = \_ todos ->
      -- Run last, so that no other pass undoes the eta-expansion.
      pure (todos ++ [CoreDoPluginPass "hdb: eta-expand IO breakpoints" etaIOBreakpoints])
  , pluginRecompile = \_ ->
      -- Recompile modules that were compiled without this plugin (or with an
      -- older version of it), for example bytecode from the hdb cache.
      pure (MaybeRecompile (fingerprintString "hdb-io-breakpoints-2"))
  }

etaIOBreakpoints :: ModGuts -> CoreM ModGuts
etaIOBreakpoints guts = do
  binds <- mapM goBind (mg_binds guts)
  pure guts { mg_binds = binds }

goBind :: CoreBind -> CoreM CoreBind
goBind (NonRec b e) = NonRec b <$> goExpr e
goBind (Rec pairs) = Rec <$> mapM (\(b, e) -> (b,) <$> goExpr e) pairs

goExpr :: CoreExpr -> CoreM CoreExpr
goExpr expr = case expr of
  Tick t@Breakpoint{} e -> goExpr e >>= etaIO . Tick t
  Tick t e -> Tick t <$> goExpr e
  App f a -> App <$> goExpr f <*> goExpr a
  Lam b e -> Lam b <$> goExpr e
  Let b e -> Let <$> goBind b <*> goExpr e
  Case scrut b ty alts -> Case <$> goExpr scrut <*> pure b <*> pure ty <*> mapM goAlt alts
  Cast e co -> (`Cast` co) <$> goExpr e
  Var{} -> pure expr
  Lit{} -> pure expr
  Type{} -> pure expr
  Coercion{} -> pure expr
  where
    goAlt (Alt con bs rhs) = Alt con bs <$> goExpr rhs

-- | If the expression has type @IO t@, wrap it in a lambda over the state
-- token. Other expressions stay as they are.
--
-- We bind @e@ with a let, and do not apply it directly. A thunk is entered
-- with an update frame. A direct application makes CorePrep evaluate @e@
-- with a case, and its continuation gets an extra BRK_FUN for step-out, which
-- adds a stop when single-stepping.
etaIO :: CoreExpr -> CoreM CoreExpr
etaIO e
  | Just (tc, [res_ty]) <- splitTyConApp_maybe ty
  , tc `hasKey` ioTyConKey
  , Just (_, co) <- instNewTyCon_maybe tc [res_ty]
    -- co :: IO t ~R# (State# RealWorld -> (# State# RealWorld, t #))
  = do
    s <- mkSysLocalM (fsLit "s") ManyTy realWorldStatePrimTy
    act <- mkSysLocalM (fsLit "act") ManyTy ty
    pure $ Cast (Lam s (Let (NonRec act e) (App (Cast (Var act) co) (Var s))))
                (mkSymCo co)
  | otherwise
  = pure e
  where
    ty = exprType e
