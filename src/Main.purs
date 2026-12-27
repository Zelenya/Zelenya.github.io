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
main = void $ rerender "main" $ siblings
  [ elem SVG [ F.attr "aria-hidden" "true" ] (map renderConnection (edges original))
  , elem Ul [ F.attr "style" ("--care-inset: " <> show (freshLabelGap + labelPadding) <> "px") ]
      (map renderNode nodes)
  , elem Div [ F.class_ "announcement", F.attr "role" "status" ] []
  ]

renderConnection :: Connection -> Tree
renderConnection { child } = elem Line [ F.attr "data-child" (describe child).key ] []

renderNode :: Node -> Tree
renderNode node = do
  let
    info = describe node
    label = elem Span [ F.attr "textContent" info.label ] []
    content caption =
      [ elem Span [ F.class_ "mark", F.attr "aria-hidden" "true" ] []
      , elem Span [ F.class_ "label" ] ([ label ] <> caption)
      ]
    item kind = elem Li [ F.attr "id" info.key, F.class_ kind ]
    linked kind url = do
      let
        target = if node == Email then [] else [ F.attr "target" "_blank", F.attr "rel" "noopener" ]
      item kind [ elem Anchor ([ F.attr "href" url ] <> target) (content []) ]
  case info.kind of
    CareRoot -> item "care"
      [ elem Button
          [ F.attr "type" "button"
          , F.attr "aria-label" "Care — Shuffle connections"
          , F.attr "disabled" ""
          ]
          (content [])
      ]
    Contact -> item "contact" (content [])
    Concept -> item (if info.mainParent == Just Care then "major" else "") (content [])
    Project ComingSoon ->
      item "project soon" (content [ elem Small [ F.attr "textContent" "Coming soon" ] [] ])
    Project (Published url) -> linked "project" url
    Link url -> linked "link" url
