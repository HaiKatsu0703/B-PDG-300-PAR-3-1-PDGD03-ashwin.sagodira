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


createMummy :: Mob
createMummy = Mummy

createArcher :: Mob
createArcher = Skeleton Bow

createKnight :: Mob
createKnight = Skeleton Sword

createWitch :: Mob
createWitch = Witch Nothing

createSorceress :: Mob
createSorceress = Witch (Just MagicWand)

create :: String -> Maybe Mob
create str
    | str == "mummy" = Just createMummy
    | str == "doomed archer" = Just createArcher
    | str == "dead knight" = Just createKnight
    | str == "witch" = Just createWitch
    | str == "sorceress" = Just createSorceress
    | otherwise  = Nothing