-- | Tests of the edits on terms that a twin makes ('Ampersand.Twin.Terms').
--
--   Every check reads term texts in the form the meatgrinder writes them,
--   with the full signature of every relation, and compares printed results,
--   so that a difference in layout cannot hide or fake a difference in the term.
module Ampersand.Test.Twin.TermsTest
  ( twinTermsTest,
  )
where

import Ampersand.Basics
import Ampersand.Core.ParseTree
import Ampersand.Core.ShowPStruct (showP)
import Ampersand.Input.ADL1.CtxError (Guarded (..))
import Ampersand.Twin.Terms (readTerm, relationUses, renameConcept, renameRelation)

twinTermsTest :: (HasLogFunc env) => RIO env Bool
twinTermsTest = do
  logInfo "Starting tests of the edits on terms of a twin."
  let failed = [check | (check, False) <- checks]
  mapM_ (\check -> logError $ "  failed: " <> display check) failed
  if null failed
    then logInfo $ "✅ Passed: " <> display (length checks) <> " checks of the edits on terms of a twin."
    else logError "❗❗❗ Failed: edits on terms of a twin."
  pure (null failed)

checks :: [(Text, Bool)]
checks =
  [ ( "renaming a relation renames every occurrence bound to it, also a flipped one",
      renamed "owns[Person*Realty];drives[Person*Car]~ |- owns[Person*Realty]~"
        == Just (printed "possesses[Person*Realty];drives[Person*Car]~ |- possesses[Person*Realty]~")
    ),
    ( "renaming a relation leaves a relation with the same name and another signature alone",
      renamed "owns[Person*Realty] /\\ owns[Company*Realty]"
        == Just (printed "possesses[Person*Realty] /\\ owns[Company*Realty]")
    ),
    ( "renaming a concept renames it in signatures, identities, complete relations and atoms",
      fmap (showP . renameConcept (cpt "Person") (cpt "Owner")) (term "I[Person];owns[Person*Realty];V[Realty*Person] /\\ \"ann\"[Person];owns[Person*Realty]")
        == Just (printed "I[Owner];owns[Owner*Realty];V[Realty*Owner] /\\ \"ann\"[Owner];owns[Owner*Realty]")
    ),
    ( "the uses of a relation come in the order of the text, the first one first",
      fmap (fmap column . relationUses (rel "owns") ownsSign) (term "drives[Person*Car];owns[Person*Realty]~ /\\ owns[Person*Realty]")
        == Just [Just 20, Just 44]
    ),
    ( "a term with an unknown relation has no use of it",
      fmap (relationUses (rel "owns") ownsSign) (term "drives[Person*Car]") == Just []
    )
  ]
  where
    renamed t = showP . renameRelation (rel "owns") ownsSign (rel "possesses") <$> term t
    printed t = fromMaybe ("unreadable: " <> t) (showP <$> term t)
    ownsSign = P_Sign (PCpt (cpt "Person")) (PCpt (cpt "Realty"))
    term :: Text -> Maybe (Term TermPrim)
    term t = case readTerm "TermsTest" t of
      Checked x _ -> Just x
      Errors _ -> Nothing
    -- Names are taken from read terms, so that the test builds no name by hand.
    rel nm = case term (nm <> "[A*B]") of
      Just (Prim (PNamedR r)) -> name r
      _ -> fatal ("TermsTest: cannot read the relation name " <> nm)
    cpt nm = case term ("I[" <> nm <> "]") of
      Just (Prim (Pid _ (PCpt c))) -> c
      _ -> fatal ("TermsTest: cannot read the concept name " <> nm)
    column o = case o of
      FileLoc (FilePos _ _ c) _ -> Just c
      _ -> Nothing
