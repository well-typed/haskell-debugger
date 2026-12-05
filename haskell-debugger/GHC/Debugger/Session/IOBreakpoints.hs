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
-- The cost is lost sharing: each run evaluates @e@ again, as with GHC's state
-- hack. Also, @seq@ on such an action no longer evaluates @e@.
--
-- The breakpoint must stay on @e@: the bytecode generator takes the location
-- and the variables of a step-out stop from the breakpoint around it. So we
-- cannot keep @e@ shared outside the lambda.
module GHC.Debugger.Session.IOBreakpoints
  ( addIOBreakpointsPlugin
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
import GHC.Types.Tickish (CoreTickish, GenTickish (..))
import GHC.Types.Unique (hasKey)

-- | Add the plugin to the static plugins of the session. It goes last, so its
-- pass runs after the passes of all other plugins.
addIOBreakpointsPlugin :: HscEnv -> HscEnv
addIOBreakpointsPlugin env =
  env { hsc_plugins = plugins { staticPlugins = staticPlugins plugins ++ [ours] } }
  where
    plugins = hsc_plugins env
    ours = StaticPlugin (PluginWithArgs ioBreakpointsPlugin []) False

ioBreakpointsPlugin :: Plugin
ioBreakpointsPlugin = defaultPlugin
  { installCoreToDos = \_ todos ->
      -- Run last, so that no other pass undoes the eta-expansion.
      pure (todos ++ [CoreDoPluginPass "hdb: eta-expand IO breakpoints" ioBreakpointsPass])
  , pluginRecompile = \_ ->
      -- The default would recompile every module on each load. With a fixed
      -- fingerprint, GHC recompiles only modules that were compiled without
      -- this plugin, for example bytecode in the hdb cache from an older hdb.
      -- Change the string when the pass changes.
      pure (MaybeRecompile (fingerprintString "hdb-io-breakpoints-4"))
  }

ioBreakpointsPass :: ModGuts -> CoreM ModGuts
ioBreakpointsPass guts = do
  binds <- mapM (goBind isSourceTopLevel) (mg_binds guts)
  pure guts { mg_binds = binds }
  where
    -- A top-level binding from the source has an external name. The
    -- simplifier floats a where binding of a top-level binding to the top
    -- level, but its name stays internal.
    isSourceTopLevel b = isExternalName (idName b)

-- | The flag @top@ is True on the value of a top-level binding from the
-- source: no lambda, no breakpoint and no let binding is above the
-- expression. There we keep a breakpoint as it is. Such a value is evaluated
-- once, and a program may build its IO action only once on purpose, for
-- example with @unsafePerformIO@. A @where@ binding is not that value: a loop
-- in the value can run it many times.
--
-- The first argument tells, for each binder, if its value is top.
goBind :: (Id -> Bool) -> CoreBind -> CoreM CoreBind
goBind top (NonRec b e) = NonRec b <$> goExpr (top b) e
goBind top (Rec pairs) = Rec <$> mapM (\(b, e) -> (b,) <$> goExpr (top b) e) pairs

goExpr :: Bool -> CoreExpr -> CoreM CoreExpr
goExpr top expr = case expr of
  Tick t@Breakpoint{} e
    | top -> Tick t <$> goExpr False e
    | otherwise -> goExpr False e >>= etaIO t
  Tick t e -> Tick t <$> goExpr top e
  App f a -> App <$> goExpr top f <*> goExpr top a
  Lam b e -> Lam b <$> goExpr False e
  Let b e -> Let <$> goBind (const False) b <*> goExpr top e
  Case scrut b ty alts -> Case <$> goExpr top scrut <*> pure b <*> pure ty <*> mapM goAlt alts
  Cast e co -> (`Cast` co) <$> goExpr top e
  Var{} -> pure expr
  Lit{} -> pure expr
  Type{} -> pure expr
  Coercion{} -> pure expr
  where
    goAlt (Alt con bs rhs) = Alt con bs <$> goExpr top rhs

-- | Put the breakpoint @t@ back on @e@. If @e@ has type @IO t@, wrap it in a
-- lambda over the state token.
--
-- We bind @tick e@ with a let, and do not apply it to @s@ directly. With a
-- direct application, CorePrep evaluates @tick e@ with a case, and the
-- bytecode generator puts a step-out BRK_FUN on the case continuation.
-- Single-stepping would then stop one extra time.
--
-- A breakpoint tick never has a free join point under it (Core Lint rejects a
-- jump under a non-soft-scoped tick), so the lambda cannot break a join point.
etaIO :: CoreTickish -> CoreExpr -> CoreM CoreExpr
etaIO t e
  | Just (tc, [res_ty]) <- splitTyConApp_maybe ty
  , tc `hasKey` ioTyConKey
  , Just (_, co) <- instNewTyCon_maybe tc [res_ty]
    -- co :: IO t ~R# (State# RealWorld -> (# State# RealWorld, t #))
  = do
    s <- mkSysLocalM (fsLit "s") ManyTy realWorldStatePrimTy
    act <- mkSysLocalM (fsLit "act") ManyTy ty
    let run = App (Cast (Var act) co) (Var s) -- unIO act s
    pure $ Cast (Lam s (Let (NonRec act (Tick t e)) run)) (mkSymCo co)
  | otherwise
  = pure (Tick t e)
  where
    ty = exprType e
