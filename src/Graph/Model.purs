module Graph.Model
  ( Node(..)
  , Kind(..)
  , ProjectStatus(..)
  , Details
  , Connection
  , ConnectionKind(..)
  , connectionKind
  , nodes
  , describe
  , mainConnections
  , alternativeConnections
  , createsCycle
  )
  where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))

data Node
  = Care
  | Design
  | StiltHouse
  | Art
  | Illustration
  | ComicBook
  | Instagram
  | Behance
  | JustDraw
  | Movies
  | Gardening
  | Water
  | Play
  | JobHunt
  | Engineering
  | DevEx
  | GitHub
  | Writing
  | DevTo
  | FunctionalProgramming
  | Course
  | AlphabetBook
  | Teaching
  | ImpurePics
  | YouTube
  | Jay
  | Email
  | LinkedIn
  | CV
  derive (Eq)

data Kind = CareRoot | Concept | Project ProjectStatus | Link String | Contact

data ProjectStatus = Published String | ComingSoon

type Details = { key :: String, label :: String, kind :: Kind, mainParent :: Maybe Node }

nodes :: Array Node
nodes =
  [ Care
  , Design
  , StiltHouse
  , Art
  , Illustration
  , ComicBook
  , Instagram
  , Behance
  , JustDraw
  , Movies
  , Gardening
  , Water
  , Play
  , JobHunt
  , Engineering
  , DevEx
  , GitHub
  , Writing
  , DevTo
  , FunctionalProgramming
  , Course
  , AlphabetBook
  , Teaching
  , ImpurePics
  , YouTube
  , Jay
  , Email
  , LinkedIn
  , CV
  ]

describe :: Node -> Details
describe = case _ of
  Care -> node "care" "Care" CareRoot Nothing
  Design -> concept "design" "Design" Care
  StiltHouse -> project "house" "Stilt House" Design "https://zelenya.com/stilt-house/"
  Art -> concept "art" "Art" Design
  Illustration -> concept "ill" "Illustration" Art
  ComicBook -> node "comic" "Comic Book" (Project ComingSoon) (Just Illustration)
  Instagram -> link "ig" "Instagram" Illustration "https://www.instagram.com/iamzelenya"
  Behance -> link "be" "Behance" Illustration "https://www.behance.net/zelenya"
  JustDraw -> project "draw" "Just Draw" Art "https://zelenya.com/just-draw"
  Movies -> project "movies" "Movies" Art "https://zelenya.com/movies"
  Gardening -> concept "garden" "Gardening" Care
  Water -> project "water" "Water" Gardening "https://github.com/Zelenya/water"
  Play -> concept "play" "Play" Care
  JobHunt -> project "game" "Job Hunt Simulator" Play "https://github.com/Zelenya/tech-simulator"
  Engineering -> concept "eng" "Software engineering" Care
  DevEx -> concept "devex" "DevEx" Engineering
  GitHub -> link "git" "GitHub" Engineering "https://github.com/Zelenya"
  Writing -> concept "writing" "Writing" Engineering
  DevTo -> link "dev" "DEV.to" Writing "https://dev.to/zelenya"
  FunctionalProgramming -> concept "fp" "Functional programming" Engineering
  Course -> project "course" "FP course" FunctionalProgramming
    "https://impurepics.thinkific.com/courses/functional-thinking"
  AlphabetBook -> project "book" "Functional Alphabet Book" FunctionalProgramming
    "https://www.amazon.com/Functional-Alphabet-Book-ImpurePics/dp/B0BGMHKG1W"
  Teaching -> concept "teach" "Teaching" FunctionalProgramming
  ImpurePics -> project "pics" "Impure Pics" Teaching "https://impurepics.com/"
  YouTube -> link "yt" "YouTube" ImpurePics "https://youtube.com/@impurepics"
  Jay -> node "contact" "Hello, I'm Jay" Contact Nothing
  Email -> link "email" "Email" Jay "mailto:zelenskyi.yevhenii@proton.me"
  LinkedIn -> link "li" "LinkedIn" Jay "https://www.linkedin.com/in/zelenya"
  CV -> link "cv" "CV" Jay "https://drive.google.com/drive/folders/0B6eLHs-RKIAGQkN1czJnLUJGdms"
  where
  node key label kind mainParent = { key, label, kind, mainParent }
  concept key label parent = node key label Concept (Just parent)
  project key label parent url = node key label (Project $ Published url) (Just parent)
  link key label parent url = node key label (Link url) (Just parent)

type Connection = { parent :: Node, child :: Node }

data ConnectionKind = CareConnection | BranchConnection

connectionKind :: Connection -> ConnectionKind
connectionKind { parent } = if parent == Care then CareConnection else BranchConnection

mainConnections :: Array Connection
mainConnections = Array.mapMaybe mainConnection nodes
  where
  mainConnection child = (describe child).mainParent <#> \parent -> { parent, child }

alternativeConnections :: Array Connection
alternativeConnections = nodes >>= \child -> alternativeParents child <#> \parent ->
  { parent, child }

alternativeParents :: Node -> Array Node
alternativeParents = case _ of
  Care -> []
  Design -> [ Play, Engineering, DevEx ]
  StiltHouse -> [ Care, Engineering ]
  Art -> [ Care, Play ]
  Illustration -> [ Teaching, Care ]
  ComicBook -> [ Writing, Art, Care ]
  Instagram -> [ Art, Care ]
  Behance -> [ Design, Care ]
  JustDraw -> [ Play, Illustration, Teaching, Care ]
  Movies -> [ Play, Design, Care ]
  Gardening -> [ Engineering, Play ]
  Water -> [ Engineering, Design, Care ]
  Play -> [ Design, Engineering, Art, Gardening ]
  JobHunt -> [ Design, Engineering, DevEx, Care ]
  Engineering -> [ Gardening, Play, Design ]
  DevEx -> [ Design, Care ]
  GitHub -> [ DevEx, Care ]
  Writing -> [ Teaching, Care ]
  DevTo -> [ Engineering, Care ]
  FunctionalProgramming -> [ Care ]
  Course -> [ Writing, Teaching, Care ]
  AlphabetBook -> [ Illustration, Teaching, Writing, Play, Care ]
  Teaching -> [ Illustration, Writing, Care ]
  ImpurePics -> [ Illustration, Writing, Play, Care ]
  YouTube -> [ Teaching, Care ]
  Jay -> []
  Email -> []
  LinkedIn -> []
  CV -> []

createsCycle :: (Node -> Maybe Node) -> Connection -> Boolean
createsCycle parentOf { parent, child } = walk [ child ] parent
  where
  walk seen current
    | Array.elem current seen = true
    | otherwise = case parentOf current of
      Nothing -> false
      Just next -> walk (Array.cons current seen) next
