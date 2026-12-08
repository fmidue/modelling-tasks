-- | Common phrasing logic for CdOd tasks
module Modelling.CdOd.Phrasing.Common (
  PhrasingStrings (..),
  phraseChangeWith,
  pluralClassName,
) where

import Modelling.Types (
  Change (..),
  )
import Modelling.CdOd.Types (
  AnyRelationship,
  NonInheritancePhrasing (..),
  OmittedDefaultMultiplicities (..),
  PhrasingKind (..),
  toPhrasing,
  )

import Control.OutputCapable.Blocks     (ArticleToUse (..))
import Data.List                        (isSuffixOf)

-- | Language-specific strings for phrasing
data PhrasingStrings = PhrasingStrings
  { changeNothing :: String
  , addPrefix :: String
  , removePrefix :: String
  , replacePrefix :: String
  , byInfix :: String
  , postProcess :: String -> String  -- ^ Post-processing function for things like trailing commas
  , phraseRelationWith :: OmittedDefaultMultiplicities
                     -> ArticleToUse
                     -> PhrasingKind
                     -> NonInheritancePhrasing
                     -> AnyRelationship String String
                     -> String
  }



-- | Plural of a class name.
-- A consonant plus @y@ changes as in @City@ -> @Cities@.
-- @x@, @z@, @ch@, @sh@ and @ss@ gain @es@ (@Box@ -> @Boxes@).
-- A lone trailing lowercase @s@ stays (@ConferenceSeries@).
-- Every other name gains an @s@ (@A@ -> @As@, @S@ -> @Ss@, @Boy@ -> @Boys@).
pluralClassName :: String -> String
pluralClassName name
  -- check-spelling:disable-line
  | endsWithConsonantY = init name ++ "ies"
  | any (`isSuffixOf` name) ["x", "z", "ch", "sh", "ss"] = name ++ "es"
  | last name == 's' = name
  | otherwise = name ++ "s"
  where
    endsWithConsonantY = case reverse name of
      -- check-spelling:disable-line
      'y' : c : _ -> c `notElem` "aeiouAEIOU"
      _ -> False

-- | Common change phrasing logic parameterized by language strings
phraseChangeWith
  :: PhrasingStrings
  -> OmittedDefaultMultiplicities
  -> ArticleToUse
  -> Bool
  -> Bool
  -> Change (AnyRelationship String String)
  -> String
phraseChangeWith strings defaultMultiplicities article byName withDir c =
  case (add c, remove c) of
  (Nothing, Nothing) -> changeNothing strings
  (Just e,  Nothing) -> addPrefix strings ++ postProcess strings (phrasingNew e)
  (Nothing, Just e ) -> removePrefix strings ++ phrasingOld e
  (Just e1, Just e2) ->
    replacePrefix strings ++ postProcess strings (phrasingOld e2)
    ++ byInfix strings ++ phrasingNew e1
  where
    phrasingOld = phraseRelationWith strings
      defaultMultiplicities
      article
      Denoted
      $ toPhrasing byName withDir
    phrasingNew = phraseRelationWith strings
      defaultMultiplicities
      IndefiniteArticle
      Participations
      $ toPhrasing False withDir
