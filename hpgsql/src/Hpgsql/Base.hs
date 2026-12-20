module Hpgsql.Base where

import Control.Monad (void, zipWithM)
import Data.Bifunctor (second)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (mapMaybe)

headMaybe :: [a] -> Maybe a
headMaybe [] = Nothing
headMaybe (x : _) = Just x

lastMaybe :: [a] -> Maybe a
lastMaybe [] = Nothing
lastMaybe [x] = Just x
lastMaybe (_ : xs) = lastMaybe xs

lastAndInit :: [a] -> ([a], Maybe a)
lastAndInit xs = case NE.nonEmpty xs of
  Nothing -> ([], Nothing)
  Just nxs -> second Just $ lastAndInitNE nxs

lastAndInitNE :: NonEmpty a -> ([a], a)
lastAndInitNE (x :| xs) =
  case NE.nonEmpty xs of
    Nothing -> ([], x)
    Just neXs ->
      let (others, l) = lastAndInitNE neXs
       in (x : others, l)

-- | Only returns a Just for list with 2 or more elements,
-- and no element from the input is missing in the returned
-- value, and no element is repeated.
lastTwoAndInit :: [a] -> ([a], Maybe (a, a))
lastTwoAndInit xs = case lastAndInit xs of
  (l, Nothing) -> (l, Nothing)
  (l, Just lst) -> case lastAndInit l of
    (_, Nothing) -> (l ++ [lst], Nothing)
    (l', Just secLst) -> (l', Just (secLst, lst))

whenNonEmpty :: [a] -> (NonEmpty a -> IO b) -> IO ()
whenNonEmpty [] _ = pure ()
whenNonEmpty (x : xs) f = void $ f (x :| xs)

ifM :: IO Bool -> IO a -> IO a -> IO a
ifM cond fTrue fFalse = do
  v <- cond
  if v then fTrue else fFalse

-- | Takes the minimum of the Just values only, or the default if there are none.
minimumOnOrDef :: (Ord b) => b -> [a] -> (a -> Maybe b) -> b
minimumOnOrDef def xs f =
  case mapMaybe f xs of
    [] -> def
    ls -> minimum ls

-- | Takes the maximum of the Just values only, or the default if there are none.
maximumOnOrDef :: (Ord b) => b -> [a] -> (a -> Maybe b) -> b
maximumOnOrDef def xs f =
  case mapMaybe f xs of
    [] -> def
    ls -> maximum ls

whenJust :: (Applicative m) => Maybe a -> (a -> m ()) -> m ()
whenJust m f = case m of
  Nothing -> pure ()
  Just v -> f v

zipWithNE_M :: (Monad m) => (a -> b -> m c) -> NonEmpty a -> NonEmpty b -> m (NonEmpty c)
zipWithNE_M f (a :| as) (b :| bs) = do
  first <- f a b
  rest <- zipWithM f as bs
  pure $ first :| rest

-- | Returns a `Nothing` unless the two provided lists have the same length.
zipAssertSameLengths :: [a] -> [b] -> Maybe [(a, b)]
zipAssertSameLengths [] [] = Just []
zipAssertSameLengths [] (_ : _) = Nothing
zipAssertSameLengths (_ : _) [] = Nothing
zipAssertSameLengths (a : as) (b : bs) = ((a, b) :) <$> zipAssertSameLengths as bs
