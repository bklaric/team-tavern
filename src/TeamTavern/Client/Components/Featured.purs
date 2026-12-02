module TeamTavern.Client.Components.Featured (featured) where

import Prelude

import Data.Array (filter)
import Data.DateTime.Instant (Instant, unInstant)
import Data.Newtype (unwrap)
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as HPA
import TeamTavern.Client.Icons as Icons
import TeamTavern.Client.Script.Ago (millisOf)
import TeamTavern.Client.Snippets.Class as HS

-- | A card a partner has at the top of one game's feed for a time, for an
-- | event or an offer. Its body is any HTML, so each card is written here,
-- | and its images are in `Client/Static/Images/Featured/`. It shows from
-- | `from` until `until`, both UTC, with `top`, such as a logo, above its
-- | title and `body` below it.
type Featured w i =
    { id :: String
    , handle :: String
    , label :: String
    , from :: String
    , until :: String
    , top :: Array (HH.HTML w i)
    , title :: String
    , body :: Array (HH.HTML w i)
    }

-- A partner's link is an advertisement, so search engines are told so.
partnerLink :: ∀ w i. String -> String -> HH.HTML w i
partnerLink href text =
    HH.a
    [ HS.class_ "button button-primary"
    , HP.href href
    , HP.target "_blank"
    , HP.rel "sponsored noopener"
    ]
    [ Icons.externalLink, HH.text text ]

cards :: ∀ w i. Array (Featured w i)
cards =
    [ { id: "contestor-valorant-open-2"
      , handle: "valorant"
      , label: "Event"
      , from: "2026-12-02T00:00:00Z"
      -- Results are in at 11:59 pm EST on December 5.
      , until: "2026-12-06T04:59:00Z"
      , top:
        [ HH.img
            [ HS.class_ "featured-logo"
            , HP.src "/images/featured/contestor.svg"
            , HP.alt "Contestor"
            , HP.width 177
            , HP.height 22
            ]
        ]
      , title: "Valorant Open II"
      , body:
        [ HH.p_
            [ HH.text $ "A free-entry 5v5 tournament on NA servers with a $1,500 prize pool. "
                <> "Instead of a bracket, you scout and challenge your own opponents. "
                <> "Play runs on Saturday, December 5, from 10 am to midnight EST."
            ]
        , HH.p [ HS.class_ "featured-note" ]
            [ HH.text $ "Rosters of 5 starters and up to 2 subs lock on Friday, December 4, at 11:59 pm EST. "
                <> "No team yet? Find one in the posts below."
            ]
        , partnerLink "https://contestor.gg/valorant-open" "Register on Contestor"
        ]
      }
    ]

-- | The game's cards showing now.
featured :: ∀ w i. Instant -> String -> Array (HH.HTML w i)
featured now handle =
    cards
    # filter (\card -> card.handle == handle && millisOf card.from <= millis && millis < millisOf card.until)
    <#> \card -> let
        headingId = "featured-" <> card.id
        in
        HH.section [ HS.class_ "featured", HPA.labelledBy headingId ] $
        [ HH.div [ HS.class_ "featured-top" ] $
            card.top <> [ HH.span [ HS.class_ "featured-label" ] [ HH.text card.label ] ]
        , HH.h2 [ HP.id headingId ] [ HH.text card.title ]
        ]
        <> card.body
    where
    millis = unwrap $ unInstant now
