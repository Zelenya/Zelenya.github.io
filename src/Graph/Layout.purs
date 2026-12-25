module Graph.Layout (LabelSide(..), Viewport(..), Target, Layout, desktop, mobile) where

import Prelude

import Graph.Geometry (Position(..))
import Graph.Model (Node(..))

data LabelSide = Above | Below | OnLeft | OnRight

data Viewport = Desktop | Mobile
  derive (Eq)

type Target = { position :: Position, labelSide :: LabelSide }

type Layout = { width :: Number, height :: Number, target :: Node -> Target }

at :: Number -> Number -> LabelSide -> Target
at x y labelSide = { position: Position { x, y }, labelSide }

desktop :: Layout
desktop = { width: 1440.0, height: 860.0, target }
  where
  target = case _ of
    Care -> at 720.0 430.0 Above
    Design -> at 570.0 371.0 Below
    StiltHouse -> at 612.0 222.0 Above
    Art -> at 438.0 298.0 Above
    Illustration -> at 292.0 258.0 Above
    ComicBook -> at 233.0 377.0 OnLeft
    Instagram -> at 188.0 199.0 OnLeft
    Behance -> at 179.0 267.0 OnLeft
    JustDraw -> at 418.0 147.0 OnRight
    Movies -> at 358.0 419.0 Below
    Gardening -> at 764.0 587.0 OnLeft
    Water -> at 728.0 721.0 OnRight
    Play -> at 568.0 520.0 OnLeft
    JobHunt -> at 485.0 651.0 Below
    Engineering -> at 887.0 405.0 Below
    DevEx -> at 873.0 233.0 Above
    GitHub -> at 762.0 281.0 Above
    Writing -> at 996.0 272.0 OnRight
    DevTo -> at 1073.0 166.0 OnRight
    FunctionalProgramming -> at 1044.0 414.0 Below
    Course -> at 1161.0 302.0 OnRight
    AlphabetBook -> at 1190.0 390.0 OnRight
    Teaching -> at 972.0 568.0 OnLeft
    ImpurePics -> at 1072.0 656.0 Below
    YouTube -> at 1204.0 631.0 OnRight
    Jay -> at 196.0 637.0 OnLeft
    Email -> at 269.0 566.0 OnRight
    LinkedIn -> at 295.0 654.0 OnRight
    CV -> at 232.0 732.0 OnRight

mobile :: Layout
mobile = { width: 390.0, height: 1340.0, target }
  where
  target = case _ of
    Care -> at 195.0 670.0 OnLeft
    Design -> at 136.0 480.0 OnLeft
    StiltHouse -> at 228.0 393.0 OnRight
    Art -> at 136.0 317.0 OnRight
    Illustration -> at 210.0 209.0 OnRight
    ComicBook -> at 278.0 296.0 Below
    Instagram -> at 100.0 103.0 Above
    Behance -> at 324.0 106.0 Above
    JustDraw -> at 70.0 190.0 Above
    Movies -> at 49.0 392.0 Below
    Gardening -> at 137.0 589.0 OnLeft
    Water -> at 60.0 518.0 Below
    Play -> at 286.0 572.0 OnRight
    JobHunt -> at 338.0 475.0 OnLeft
    Engineering -> at 230.0 795.0 OnRight
    DevEx -> at 108.0 749.0 OnLeft
    GitHub -> at 290.0 665.0 Above
    Writing -> at 123.0 864.0 OnLeft
    DevTo -> at 72.0 950.0 Below
    FunctionalProgramming -> at 230.0 936.0 OnRight
    Course -> at 123.0 995.0 Below
    AlphabetBook -> at 285.0 1042.0 Below
    Teaching -> at 195.0 1070.0 OnLeft
    ImpurePics -> at 136.0 1160.0 OnLeft
    YouTube -> at 62.0 1236.0 Below
    Jay -> at 254.0 1204.0 OnLeft
    Email -> at 201.0 1273.0 Below
    LinkedIn -> at 306.0 1273.0 Below
    CV -> at 326.0 1150.0 OnRight
