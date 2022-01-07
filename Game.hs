data Item =
  Sword |
  Bow   |
  MagicWand deriving Eq

instance (Show Item) where
    show Sword = "sword"
    show Bow = "bow"
    show MagicWand = "magic wand"