{-|
  Copyright   : (C) 2026 QBayLogic B.V.
  License     : BSD2 (see the file LICENSE)
  Maintainer  : QBayLogic B.V. <devops@qbaylogic.com>

  Clock-domain names shared by runtime reflection and the Clash compiler.
-}

module Clash.Signal.Internal.Name
  ( DomainName(..)
  , renderDomainName
  ) where

-- | A nominal type name. Applications include kind arguments, so e.g.
-- @Proxy :: Type -> Type@ and @Proxy :: Bool -> Type@ remain distinct.
data DomainName
  = DomainName String
  | DomainApp DomainName DomainName

-- | Render without compiler uniques or pretty-printer settings. Literal names
-- use Haskell escaping; constructor names include their unit and module.
renderDomainName :: DomainName -> String
renderDomainName name = go False name ""
 where
  go nested (DomainApp f a) =
    showParen nested (go False f . showChar ' ' . go True a)
  go _ (DomainName atom) = showString atom
