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
  , alternativeParents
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
  | Drawing
  | Instagram
  | Behance
  | Gardening
  | Water
  | Play
  | JobHuntSimulator
  | JustDraw
  | Engineering
  | DevEx
  | GitHub
  | FunctionalProgramming
  | Course
  | Stories
  | Movies
  | ComicBook
  | Writing
  | DevTo
  | Teaching
  | AlphabetBook
  | ImpurePics
  | YouTube
  | Jay
  | Email
  | LinkedIn
  | CV
  derive (Eq)

data Kind = CareRoot | Concept | Project ProjectStatus | Link String | Contact

data ProjectStatus = Published String | ComingSoon

type Details =
  { key :: String, label :: String, kind :: Kind, mainParent :: Maybe Node }

nodes :: Array Node
nodes =
  [ Care
  , Design
  , StiltHouse
  , Art
  , Drawing
  , Instagram
  , Behance
  , Gardening
  , Water
  , Play
  , JobHuntSimulator
  , JustDraw
  , Engineering
  , DevEx
  , GitHub
  , FunctionalProgramming
  , Course
  , Stories
  , Movies
  , ComicBook
  , Writing
  , DevTo
  , Teaching
  , AlphabetBook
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
  Art -> concept "art" "Art" Care
  Drawing -> concept "ill" "Drawing" Art
  Instagram -> link "ig" "Instagram" Drawing "https://www.instagram.com/iamzelenya"
  Behance -> link "be" "Behance" Drawing "https://www.behance.net/zelenya"
  Gardening -> concept "garden" "Gardening" Care
  Water -> project "water" "Water" Gardening "https://github.com/Zelenya/water"
  Play -> concept "play" "Play" Care
  JobHuntSimulator -> project "game" "Job Hunt Sim" Play "https://github.com/Zelenya/tech-simulator"
  JustDraw -> project "draw" "Just Draw" Play "https://zelenya.com/just-draw"
  Engineering -> concept "eng" "Engineering" Care
  DevEx -> concept "devex" "DevEx" Engineering
  GitHub -> link "git" "GitHub" Engineering "https://github.com/Zelenya"
  FunctionalProgramming -> concept "fp" "FP" Engineering
  Course -> project "course" "FP course" FunctionalProgramming
    "https://impurepics.thinkific.com/courses/functional-thinking"
  Stories -> concept "stories" "Stories" Care
  Movies -> project "movies" "Movies" Stories "https://zelenya.com/movies"
  ComicBook -> node "comic" "Comic Book" (Project ComingSoon) (Just Stories)
  Writing -> concept "writing" "Writing" Stories
  DevTo -> link "dev" "DEV.to" Writing "https://dev.to/zelenya"
  Teaching -> concept "teach" "Teaching" Care
  AlphabetBook -> project "book" "FP ABC Book" Teaching
    "https://www.amazon.com/Functional-Alphabet-Book-ImpurePics/dp/B0BGMHKG1W"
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

alternativeParents :: Node -> Array Node
alternativeParents = case _ of
  Care -> []
  Design -> [ Play, Engineering, DevEx, Art ]
  StiltHouse -> [ Art, Play, Engineering, Care ]
  Art -> [ Design, Stories, Play, Teaching ]
  Drawing -> [ Design, Stories, Play, Teaching, Care ]
  Instagram -> [ Art, Design, Stories, JustDraw, Care ]
  Behance -> [ Design, Art, Care ]
  Gardening -> [ Design, Engineering, Play, Teaching ]
  Water -> [ Engineering, Design, GitHub, Care ]
  Play -> [ Design, Engineering, Art, Gardening, Stories, Teaching ]
  JobHuntSimulator -> [ Stories, Design, Engineering, DevEx, GitHub, Care ]
  JustDraw -> [ Drawing, Art, Design, Engineering, Teaching, Care ]
  Engineering -> [ Gardening, Play, Design, Teaching, Art ]
  DevEx -> [ Design, Teaching, Writing, FunctionalProgramming, Care ]
  GitHub -> [ DevEx, FunctionalProgramming, Water, JobHuntSimulator, Care ]
  FunctionalProgramming -> [ Teaching, Writing, Play, DevEx, Care ]
  Course -> [ Teaching, ImpurePics, Writing, Engineering, Care ]
  Stories -> [ Writing, Art, Drawing, Play, Teaching ]
  Movies -> [ Art, Play, Design, Writing, Care ]
  ComicBook -> [ Drawing, Writing, Art, Play, Design, Care ]
  Writing -> [ Engineering, Teaching, FunctionalProgramming, Art, Play, Care ]
  DevTo -> [ Engineering, FunctionalProgramming, DevEx, Teaching, Care ]
  Teaching -> [ FunctionalProgramming, Engineering, Drawing, Writing, Stories, Play ]
  AlphabetBook -> [ FunctionalProgramming, Drawing, Writing, Stories, ImpurePics, Play, Care ]
  ImpurePics -> [ FunctionalProgramming, Drawing, Writing, Play, Engineering, Art, Care ]
  YouTube -> [ Teaching, FunctionalProgramming, Stories, Drawing, Engineering, Care ]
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
