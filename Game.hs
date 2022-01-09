data Item =
  Sword |
  Bow   |
  MagicWand deriving Eq

data Mob =
    Mummy   |
    Skeleton Item   |
    Witch (Maybe Item)  deriving (Eq)


instance Show Item where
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
create str = case str of
    "mummy" -> Just createMummy
    "dead knight" -> Just createKnight
    "doomed archer" -> Just createArcher
    "witch" -> Just createWitch
    "sorceress" -> Just createSorceress
    _ -> Nothing

check :: String -> Bool
check str 
 | str == "Witch" = True
 | str == "Skeleton" = True
 | otherwise = False

equip :: Item -> Mob -> Maybe Mob
equip item mob = case mob of
    Mummy -> Nothing
    Witch _-> Just (Witch (Just item)) 
    Skeleton _-> Just (Skeleton item)

instance Show Mob where
    show Mummy = "mummy"
    show (Skeleton Bow) = "doomed archer"
    show (Skeleton Sword) = "dead knight"
    show (Skeleton MagicWand) = "skeleton holding a magic wand"
    --show (Witch MagicWand) = "sorceress"
    show (Witch _) = "witch"
    --show (Witch Sword) = "witch holding a sword"
    --show (Witch Bow) = "witch holding a bow"
