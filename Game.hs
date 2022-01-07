data Item =
  Sword |
  Bow   |
  MagicWand deriving Eq

data Mob =
    Mummy   |
    Skeleton Item   |
    Witch (Maybe Item)  deriving (Eq, Show)


instance (Show Item) where
    show Sword = "sword"
    show Bow = "bow"
    show MagicWand = "magic wand"