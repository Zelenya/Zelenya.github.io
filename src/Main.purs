module Main (main) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Graph.Geometry (Position(..))
import Graph.Layout (LabelSide(..), Layout, desktop, mobile)
import Graph.Model
  ( Connection
  , ConnectionKind(..)
  , Kind(..)
  , Node(..)
  , ProjectStatus(..)
  , connectionKind
  , describe
  , mainConnections
  , nodes
  )
import Hylograph.HATS (ElementType(..), Tree, elem, siblings)
import Hylograph.HATS.Friendly as F
import Hylograph.HATS.InterpreterTick (rerender)

main :: Effect Unit
main = void $ rerender "main" $ siblings
  [ connections "desktop" desktop
  , connections "mobile" mobile
  , elem Ul [] (map renderNode nodes)
  , elem Div [ F.class_ "announcement", F.attr "role" "status" ] []
  ]

connections :: String -> Layout -> Tree
connections name layout = elem SVG
  [ F.class_ name
  , F.attr "aria-hidden" "true"
  , F.viewBox 0.0 0.0 layout.width layout.height
  , F.preserveAspectRatio "none"
  ]
  (map (renderConnection layout) mainConnections)

renderConnection :: Layout -> Connection -> Tree
renderConnection layout connection@{ child, parent } =
  let
    Position start = (layout.target parent).position
    Position end = (layout.target child).position
    style = case connectionKind connection of
      CareConnection -> [ F.class_ "care-connection" ]
      BranchConnection -> []
  in
    elem Line
      ( [ F.attr "data-child" (describe child).key
        , F.x1 start.x
        , F.y1 start.y
        , F.x2 end.x
        , F.y2 end.y
        ]
          <> style
      )
      []

renderNode :: Node -> Tree
renderNode node =
  let
    info = describe node
    large = desktop.target node
    small = mobile.target node
    Position largePosition = large.position
    Position smallPosition = small.position
    classes kind = (if kind == "" then "" else kind <> " ")
      <> "desktop-"
      <> sideName large.labelSide
      <> " mobile-"
      <> sideName small.labelSide
    percent n size = "calc(100% * " <> show n <> " / " <> show size <> ")"
    placement = "--x:"
      <> percent largePosition.x desktop.width
      <> ";--y:"
      <> percent largePosition.y desktop.height
      <> ";--mx:"
      <> percent smallPosition.x mobile.width
      <> ";--my:"
      <> percent smallPosition.y mobile.height
    label = elem Span [ F.attr "textContent" info.label ] []
    content caption =
      [ elem Span [ F.class_ "mark", F.attr "aria-hidden" "true" ] []
      , elem Span [ F.class_ "label" ] ([ label ] <> caption)
      ]
    item kind = elem Li [ F.attr "id" info.key, F.class_ (classes kind), F.style placement ]
    linked kind url =
      let
        target = if node == Email then [] else [ F.attr "target" "_blank", F.attr "rel" "noopener" ]
      in
        item kind [ elem Anchor ([ F.attr "href" url ] <> target) (content []) ]
  in
    case info.kind of
      CareRoot -> item "care"
        [ elem Button
            [ F.attr "type" "button", F.attr "aria-label" "Care — reset connections", F.attr "disabled" "" ]
            (content [])
        ]
      Contact -> item "contact" (content [])
      Concept -> item (if info.mainParent == Just Care then "major" else "") (content [])
      Project ComingSoon ->
        item "project soon" (content [ elem Small [ F.attr "textContent" "Coming soon" ] [] ])
      Project (Published url) -> linked "project" url
      Link url -> linked "link" url

sideName :: LabelSide -> String
sideName = case _ of
  Above -> "above"
  Below -> "below"
  OnLeft -> "left"
  OnRight -> "right"
