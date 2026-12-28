module Main (main) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Graph.Connections (edges, original)
import Graph.Model (Connection, Kind(..), Node(..), ProjectStatus(..), describe, nodes)
import Graph.Placement (freshLabelGap)
import Hylograph.HATS (ElementType(..), Tree, elem, siblings)
import Hylograph.HATS.Friendly as F
import Hylograph.HATS.InterpreterTick (rerender)
import Physics.Spacing (labelPadding)

main :: Effect Unit
main = void $ rerender "#graph" $ siblings
  [ elem SVG [ F.attr "aria-hidden" "true" ] (map renderConnection (edges original))
  , elem Ul
      [ F.attr "role" "list"
      , F.attr "style" ("--care-inset: " <> show (freshLabelGap + labelPadding) <> "px")
      ]
      (map renderNode nodes)
  , elem Div [ F.class_ "announcement", F.attr "role" "status" ] []
  ]

renderConnection :: Connection -> Tree
renderConnection { child } = elem Line [ F.attr "data-child" (describe child).key ] []

signature :: Tree
signature = elem SVG
  [ F.class_ "signature"
  , F.attr "viewBox" "0 0 35 8"
  , F.attr "aria-hidden" "true"
  , F.attr "preserveAspectRatio" "none"
  ]
  [ elem Path [ F.attr "d" "M0 5Q7 0 12 4T23 4T35 3", F.attr "pathLength" "1" ] [] ]

renderNode :: Node -> Tree
renderNode node = case info.kind of
  CareRoot ->
    item "care" [] [ elem Button [ F.attr "type" "button", F.attr "disabled" "" ] (content []) ]
  Contact -> item "contact" [ F.attr "aria-label" info.label ] (content [])
  Concept -> item (if info.mainParent == Just Care then "major" else "")
    ([ F.attr "aria-label" info.label ] <> relationship)
    (content (if node == Art then [ signature ] else []))
  Project ComingSoon ->
    item "project soon" ([ F.attr "aria-label" (info.label <> ", coming soon") ] <> relationship)
      (content [ elem Small [ F.attr "textContent" "Coming soon" ] [] ])
  Project (Published url) -> linked "project" url
  Link url -> linked "link" url
  where
  info = describe node
  label = elem Span [ F.attr "textContent" info.label ] []
  drawing = elem Span
    [ F.class_ "drawing", F.attr "style" ("--strip: url(img/pics/" <> info.key <> ".webp)") ] []
  icon = elem Span
    [ F.class_ "icon", F.attr "style" ("mask-image: url(img/icons/" <> info.key <> ".svg)") ] []
  artwork = case info.kind of
    CareRoot -> [ drawing ]
    Project _ -> [ drawing ]
    Concept -> []
    Contact -> []
    Link _ -> [ icon ]
  content caption =
    [ elem Span [ F.class_ "mark", F.attr "aria-hidden" "true" ] artwork
    , elem Span [ F.class_ "label" ] ([ label ] <> caption)
    ]
  relationship = case info.mainParent of
    Just parent -> [ F.attr "aria-description" ("Connected to " <> (describe parent).label) ]
    Nothing -> []
  item kind attrs = elem Li ([ F.attr "id" info.key, F.class_ kind ] <> attrs)
  linked kind url =
    item kind [] [ elem Anchor ([ F.attr "href" url ] <> target <> relationship) (content []) ]
    where
    target = if node == Email then [] else [ F.attr "target" "_blank", F.attr "rel" "noopener" ]
