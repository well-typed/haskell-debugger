{-# LANGUAGE CPP, NamedFieldPuns, TupleSections, LambdaCase,
   DuplicateRecordFields, RecordWildCards, TupleSections, ViewPatterns,
   TypeApplications, ScopedTypeVariables, BangPatterns, DerivingVia,
   TypeAbstractions, DataKinds #-}

-- | Construct information about variables and other things from Ids/TyThings/Terms.
module GHC.Debugger.Stopped.Variables
  (

    -- * Info from Id/TyThing
    idToVarInfo
  , tyThingToVarInfo

    -- * Info from Terms
  , termToVarInfo
  , termVarFields

    -- * Context
  , getFamInstEnvs'
  ) where

import Control.Monad.Reader
import qualified Colog.Core as Logger

import GHC
import GHC.Types.FieldLabel
import GHC.Types.Id.Info
import GHC.Types.Var
import GHC.Runtime.Eval
import GHC.Core.DataCon
import GHC.Core.FamInstEnv (topNormaliseType_maybe, emptyFamInstEnvs)
import GHC.Core.TyCo.Rep
import GHC.Core.Reduction (Reduction(..))
import GHC.Tc.Instance.Family (tcGetFamInstEnvs, FamInstEnvs)
import qualified GHC.Runtime.Debugger     as GHCD
import qualified GHC.Runtime.Heap.Inspect as GHCI

import GHC.Debugger.Monad
import GHC.Debugger.Interface.Messages
import GHC.Debugger.Runtime.Instances
import GHC.Debugger.Runtime.Term
import GHC.Debugger.Runtime.Term.Key
import GHC.Debugger.Utils

--------------------------------------------------------------------------------
-- Id/TyThing
--------------------------------------------------------------------------------

-- | Get the value and type of a given 'Id' as rendered strings in 'VarInfo'.
#ifdef GHC_HAS_MULTITHREADED_DBG
idToVarInfo :: Id -> Debugger (Maybe VarInfo)
idToVarInfo (GHC.AnId -> tt) = Just <$> do
  fam_envs <- getFamInstEnvs'
  tyThingToVarInfo fam_envs tt
#else
-- this is no longer needed in HEAD since ExecBreaks now return Ids.
idToVarInfo :: Name -> Debugger (Maybe VarInfo)
idToVarInfo n = do
  GHC.lookupName n >>= \case
    Nothing -> do
      liftIO . putStrLn =<< display (text "Failed to lookup name: " <+> ppr n)
      pure Nothing
    Just tt -> Just <$> do
      fam_envs <- getFamInstEnvs'
      tyThingToVarInfo fam_envs tt
#endif

-- | 'TyThing' to 'VarInfo'. The 'Bool' argument indicates whether to force the
-- value of the thing (as in @True = :force@, @False = :print@)
tyThingToVarInfo :: FamInstEnvs -> TyThing -> Debugger VarInfo
tyThingToVarInfo fam_envs t = case t of
  AConLike c -> VarInfo <$> display c <*> display t <*> display t <*> pure False <*> pure NoVariables
  ATyCon c   -> VarInfo <$> display c <*> display t <*> display t <*> pure False <*> pure NoVariables
  ACoAxiom c -> VarInfo <$> display c <*> display t <*> display t <*> pure False <*> pure NoVariables
  AnId i
    | DataConWrapId data_con <- idDetails i
    -- Newtype cons don't have a runtime representation, so we can't obtain
    -- terms! Simply print the newtype cons like we do data cons.
    -- See Note [Newtype workers]
    , isNewTyCon (dataConTyCon data_con)
    -> VarInfo <$> display data_con <*> display t <*> display t <*> pure False <*> pure NoVariables
  AnId i -> do
    let key = FromId i
    term <- obtainTerm key
    termToVarInfo fam_envs key term

--------------------------------------------------------------------------------
-- Terms
--------------------------------------------------------------------------------

-- | Construct the VarInfos of the fields ('VarFields') of the given 'TermKey'/'Term'
--
-- This is used to come up with terms for the fields of an already `seq`ed
-- variable which was expanded.
termVarFields :: FamInstEnvs -> TermKey -> Term -> Debugger VarFields
termVarFields fam_envs top_key top_term = do

  vcVarFields <- debugFieldsTerm top_term

  case vcVarFields of
    -- The custom instance case (top_term should always be a @Term@ if @Just@)
    Just fls -> do

      let keys = map (\(f_name, f_term) -> FromCustomTerm top_key f_name f_term) fls
      VarFields <$> mapM (\k -> obtainTerm k >>= termToVarInfo fam_envs k) keys

    -- The general case
    _ -> case top_term of
      -- Make 'VarInfo's for the first layer of subTerms only.
      Term{dc=Right dc, subTerms=_{- don't use directly! go through @obtainTerm@ -}} -> do
        case dataConFieldLabels dc of
          -- Not a record type,
          -- Use indexed fields
          [] -> do
            let keys = zipWith (\ix _ -> FromPath top_key (PositionalIndex ix)) [1..] (dataConRepArgTys dc)
            VarFields <$> mapM (\k -> obtainTerm k >>= termToVarInfo fam_envs k) keys
          -- Is a record data con,
          -- Use field labels
          dataConFields -> do
            let mkPath ix Nothing = FromPath top_key (PositionalIndex ix)
                mkPath ix (Just fld) = FromPath top_key (LabeledField ix (flSelector fld))
                keys = zipWith mkPath [1..] ((Nothing <$ dataConOtherTheta dc) ++ (map Just dataConFields))
            VarFields <$> mapM (\k -> obtainTerm k >>= termToVarInfo fam_envs k) keys
      NewtypeWrap{dc=Right dc, wrapped_term=_{- don't use directly! go through @obtainTerm@ -}} -> do
        case dataConFieldLabels dc of
          [] -> do
            let key = FromPath top_key (PositionalIndex 1)
            wvi <- obtainTerm key >>= termToVarInfo fam_envs key
            return (VarFields [wvi])
          [fld] -> do
            let key = FromPath top_key (LabeledField 1 (flSelector fld))
            wvi <- obtainTerm key >>= termToVarInfo fam_envs key
            return (VarFields [wvi])
          _ -> error "unexpected number of Newtype fields: larger than 1"
      RefWrap{wrapped_term=_{- don't use directly! go through @obtainTerm@ -}} -> do
        let key = FromPath top_key (PositionalIndex 1)
        wvi <- obtainTerm key >>= termToVarInfo fam_envs key
        return (VarFields [wvi])
      _ -> return (VarFields [])


-- | Construct a 'VarInfo' from the given 'TermKey' of the variable and the 'Term' it binds
--
-- The @FamInstEnvs@ is used to look through newtypes and type families when
-- checking if suspensions are of function type.
termToVarInfo :: FamInstEnvs -> TermKey -> Term -> Debugger VarInfo
termToVarInfo fam_envs key term0 = do
  -- Make a VarInfo for a term
  let
    ty = GHCI.termType term0

  varName <- display key
  varType <- display ty
  case term0 of
    t | Suspension{} <- unwrapNewtype t, isFunctionType ty -> do
      return VarInfo
        { varName
        , varType
        , varValue = "<fn> :: " ++ varType
        , varRef = NoVariables
        , isThunk = False
        }

    -- The simple case: The term is a a thunk...
    Suspension{} -> do
      varRef <- SpecificVariable <$> registerTermKey key -- allows forcing the thunk
      return VarInfo
        { varName
        , varType
        , varValue = "_"
        , varRef
        , isThunk = True
        }

    -- Otherwise, try to apply and decode a custom 'DebugView', or default to
    -- the inspecting the original term generically
    _ -> do

      -- Try to apply `DebugView.debugValue`
      mterm <- debugValueTerm term0

      case mterm of
        -- Default to generic representation
        Nothing -> do

          let
            -- In the general case, scrape the subterms to display as the var's value.
            -- The structure is displayed in the editor itself by expanding the
            -- variable sub-fields
            termHead t = case t of
               Term{} -> t{subTerms = []}
               _      -> t

          varValue <- display =<< GHCD.showTerm (termHead term0)

          -- The VarReference allows user to expand variable structure and inspect its value.
          -- Here, we do not want to allow expanding a term that is fully evaluated.
          -- We only want to return @SpecificVariable@ (which allows expansion) for
          -- values with sub-fields or thunks.
          varRef <- do
            if hasDirectSubTerms term0
             then do
                SpecificVariable <$> registerTermKey key
             else do
                return NoVariables

          return VarInfo
            { varName, varType
            , isThunk = False
            , varValue, varRef }

        Just VarValueResult{varValueResultExpandable=varExpandable, varValueResult=value} -> do

          varRef <-
            if varExpandable
            then do
                SpecificVariable <$> registerTermKey key
             else do
                return NoVariables
          return VarInfo
            { varName, varType
            , isThunk = False
            , varValue = value
            , varRef
            }

  where
    hasDirectSubTerms = \case
      Suspension{}   -> False
      Prim{}         -> False
      NewtypeWrap{}  -> True
      RefWrap{}      -> True
      Term{subTerms} -> not $ null $ subTerms
    -- Check for function types explicitly since they seem to always match Suspension
    -- but should not be shown as thunks in the UI.
    isFunctionType = \case
      (FunTy _ _ _ _) -> True
      (ForAllTy _ t)  -> isFunctionType t
      (topNormaliseType_maybe fam_envs -> Just Reduction{..})
        -> isFunctionType reductionReducedType
      _ -> False
    -- FIXME: couldn't find test case where this is needed.
    unwrapNewtype (NewtypeWrap {wrapped_term}) = unwrapNewtype wrapped_term
    unwrapNewtype x = x

--------------------------------------------------------------------------------
-- Context
--------------------------------------------------------------------------------

-- | Thin wrapper around @tcGetFamInstEnvs@, using @runTcInteractive@
getFamInstEnvs' :: Debugger FamInstEnvs
getFamInstEnvs' = do
  hsc_env <- getSession
  (err_msgs, res) <- liftIO $
    runTcInteractive
#if MIN_VERSION_ghc(10,1,0)
      NoTcMPlugins
#endif
      hsc_env
      tcGetFamInstEnvs
  case res of
    Just fam_envs -> pure fam_envs
    Nothing -> do
      logSDoc Logger.Debug
        $ text "Couldn't lookup FamInstEnvs to normalise type for VarInfo,"
        <+> text "using empty ones."
        $$  ppr err_msgs
      return emptyFamInstEnvs

--------------------------------------------------------------------------------
-- Utils
--------------------------------------------------------------------------------

_ppr_term :: Term -> SDoc
_ppr_term t = case t of
  Term{dc,subTerms} -> annotate "T:" $
    either text ppr dc <+> ppr (map _ppr_term subTerms)
  Prim{valRaw} -> annotate "P:" $ ppr valRaw
  Suspension{bound_to,ctype} -> annotate "S:" $ ppr bound_to <+> text (show ctype)
  NewtypeWrap{dc,wrapped_term} ->
    annotate "N:" $ either text ppr dc <+> _ppr_term wrapped_term
  RefWrap{wrapped_term} -> annotate "R:" $ _ppr_term wrapped_term
  where
    annotate tag d = parens $ text tag <+> ppr (ty t) <+> text "∋" <+> d
