{-|
  Copyright   :  (C) 2017, Google Inc.,
                     2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  Christiaan Baaij <christiaan.baaij@gmail.com>

  Names
-}

{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}

module Clash.Core.Name
  ( module Clash.Core.Name
  , noSrcSpan
  )
where

import           Control.DeepSeq                        (NFData)
import           Data.Binary                            (Binary)
import           Data.Char                              (isAlpha, isAlphaNum)
import           Data.Function                          (on)
import           Data.Hashable                          (Hashable (..))
import           Data.Text                              (Text, append)
import qualified Data.Text                              as Text
import           GHC.BasicTypes.Extra                   ()
import           GHC.Generics                           (Generic)
import           GHC.SrcLoc.Extra                       ()
import           GHC.Types.SrcLoc
  (SrcSpan, leftmost_smallest, noSrcSpan)

import           Clash.Unique

data Name a
  = Name
  { nameSort   :: NameSort
  , nameOcc    :: !OccName
  -- ^ Spelling used by Clash for display and primitive lookup. It can
  -- include a module name and may change when Clash renames a binder.
  , nameUniq   :: {-# UNPACK #-} !Unique
  , nameLoc    :: !SrcSpan
  , nameStable :: Text
  -- ^ For names imported from GHC, the result of @nameStableString@.
  -- For example, two external types with the same 'nameOcc' in different
  -- packages have different unit identifiers here. Clash uses this spelling
  -- for clock names that must agree with runtime type reflection.
  }
  deriving (Show,Generic,NFData,Binary)

-- | N.B.: Equality checking only compares uniques, which only identify a name
-- within one scope. If you want structural equality, use `eqName`.
instance Eq (Name a) where
  (==) = (==) `on` nameUniq
  (/=) = (/=) `on` nameUniq

-- | N.B.: Comparison only looks at uniques, which only identify a name within
-- one scope. If you want structural comparison, use `ordName`.
instance Ord (Name a) where
  compare = compare `on` nameUniq

-- | Structural equality on 'Name's. See 'ordName'.
eqName :: Name a -> Name a -> Bool
eqName n1 n2 = ordName n1 n2 == EQ

-- | Compare the unique, sort, occurrence and source span. The derived
-- spelling in 'nameStable' does not participate in this comparison.
--
-- 'SrcSpan's are compared with 'leftmost_smallest', which treats all unhelpful
-- spans alike, matching how they are hashed in "Clash.Core.Subst".
ordName :: Name a -> Name a -> Ordering
ordName n1 n2 =
  compare (nameUniq n1) (nameUniq n2)
    <> compare (nameSort n1) (nameSort n2)
    <> compare (nameOcc n1) (nameOcc n2)
    <> leftmost_smallest (nameLoc n1) (nameLoc n2)

instance Hashable (Name a) where
  hashWithSalt salt nm = hashWithSalt salt (nameUniq nm)

instance Uniquable (Name a) where
  getUnique = nameUniq
  setUnique nm u = nm {nameUniq=u}

type OccName = Text

-- | Drop the module qualification of a name, e.g. @Clash.Sized.Vector.Cons@
-- becomes @Cons@.
unqualifiedOcc :: OccName -> OccName
unqualifiedOcc = snd . Text.breakOnEnd "."

-- | Whether text is a plain (Haskell) identifier, i.e., not an operator. These
-- can be used as (part of) names in HDL.
isIdentifierText :: Text -> Bool
isIdentifierText t = case Text.uncons t of
  Just (c, _) -> (isAlpha c || c == '_') && Text.all isIdChar t
  Nothing -> False
 where
  isIdChar c = isAlphaNum c || c == '_' || c == '\''

data NameSort
  = User
  | System
  | Internal
  deriving (Eq,Ord,Show,Generic,NFData,Hashable,Binary)

mkUnsafeName
  :: NameSort
  -> Text
  -> Unique
  -> Name a
mkUnsafeName ns s i = Name ns s i noSrcSpan ("$unsafe" `append` s)

mkUnsafeSystemName
  :: Text
  -> Unique
  -> Name a
mkUnsafeSystemName s i = Name System s i noSrcSpan ("$unsafe" `append` s)

mkUnsafeInternalName
  :: Text
  -> Unique
  -> Name a
mkUnsafeInternalName s i =
  Name Internal ("c$" `append` s) i noSrcSpan ("$unsafe" `append` s)

appendToName :: Name a -> Text -> Name a
appendToName (Name sort nm uniq loc sn) s = Name Internal nm2 uniq loc sn1
  where
    nm1 = case sort of {Internal -> nm; _ -> "c$" `append` nm}
    nm2 = nm1 `append` s
    sn1 = sn `append` s
