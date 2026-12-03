-- | Tests of 'idWithoutType'', the text by which the JSON files of a prototype name a concept,
--   a relation's source and target, and the concepts of a rule or an interface.
--
--   The prototype framework looks such a text up among the names in `concepts.json`, which
--   holds the full name of a concept. A concept in a name space, such as
--   PrototypeContext.NavMenuItem, has a dot in its name, so 'idWithoutType'' must keep that dot.
--   In v6.2.0 it wrote PrototypeContextNavMenuItem, and the installer of every prototype stopped
--   with "Concept 'PrototypeContextNavMenuItem' is not defined".
module Ampersand.Test.Names.IdWithoutTypeTest
  ( idWithoutTypeTest,
  )
where

import Ampersand.Basics

-- | A thing whose unique text is given, so the test reaches the default 'idWithoutType''.
newtype Shown = Shown Text1
  deriving (Eq)

instance Unique Shown where
  showUnique (Shown t) = t

cases :: [Text]
cases =
  [ "NavMenuItem",
    "PrototypeContext.NavMenuItem",
    "FormalAmpersand.Concept",
    "Shop.Order.Line"
  ]

idWithoutTypeTest :: (HasLogFunc env) => RIO env Bool
idWithoutTypeTest = and <$> mapM check cases
  where
    check t =
      let got = text1ToText . idWithoutType' . Shown . toText1Unsafe $ t
       in if got == t
            then do
              logInfo . display $ "✅ Passed: idWithoutType' keeps " <> t
              pure True
            else do
              logError . display $ "❗❗❗ Failed: idWithoutType' of " <> t <> " gave " <> got
              pure False
