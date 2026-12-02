module TeamTavern.Server.Guide.Guides (Guide, guides) where

import Prelude

import Data.Array (sortBy)
import TeamTavern.Routes.Guide.ViewGuide (GuideGame)

foreign import apexLegendsRankedWithFriendsText :: String

foreign import counterStrike2RankedWithFriendsText :: String

foreign import deadlockRankedWithFriendsText :: String

foreign import dota2BattleCupText :: String

foreign import dota2RankedWithFriendsText :: String

foreign import fncsTeamText :: String

foreign import joinAnEsportsTeamText :: String

foreign import leagueOfLegendsClashText :: String

foreign import leagueOfLegendsRankedWithFriendsText :: String

foreign import makeAnEsportsTeamText :: String

foreign import marvelRivalsChampionshipTeamText :: String

foreign import marvelRivalsRankedWithFriendsText :: String

foreign import overwatchRankedWithFriendsText :: String

foreign import rainbowSixSiegeRankedWithFriendsText :: String

foreign import rocketLeagueClubsText :: String

foreign import rocketLeagueTournamentsText :: String

foreign import theFinalsRankedWithFriendsText :: String

foreign import valorantPremierText :: String

foreign import valorantRankedWithFriendsText :: String

foreign import markdownToHtml :: String -> String

-- | The slug is the guide's URL, so it never changes. `updated` is the date a
-- | fact in the guide last changed. The dates are ISO. A guide that names one
-- | game in `games` shows its cover in the guides list and on a shared link;
-- | any other guide shows the logo.
type Guide =
    { slug :: String
    , heading :: String
    , title :: String
    , description :: String
    , published :: String
    , updated :: String
    , games :: Array GuideGame
    , html :: String
    }

-- | The guides last updated come first. Each is turned into HTML once, as the
-- | server starts.
guides :: Array Guide
guides = sortBy (flip $ comparing _.updated)
    [ { slug: "join-an-esports-team"
      , heading: "How to join an esports team"
      , title: "How to join an esports team: the way in for Valorant, League, CS2 and more"
      , description: "Most esports teams are amateur five-stacks playing Premier, Clash, ESEA or Siege Cup. "
            <> "Here's what each game asks of your account, what teams look for, and where to find one."
      , published: "2026-09-29"
      , updated: "2026-12-02"
      , games: []
      , html: markdownToHtml joinAnEsportsTeamText
      }
    , { slug: "make-an-esports-team"
      , heading: "How to make an esports team"
      , title: "How to make an esports team: a captain's guide for Valorant, League, CS2 and more"
      , description: "Starting an amateur team? How to pick your format, recruit for the roles you're missing, "
            <> "run tryouts, find scrims, and the roster rules each game's tournament enforces."
      , published: "2026-09-29"
      , updated: "2026-11-16"
      , games: []
      , html: markdownToHtml makeAnEsportsTeamText
      }
    , { slug: "marvel-rivals-championship-team"
      , heading: "How to build a Marvel Rivals Championship team"
      , title: "Marvel Rivals Championship: how to build a Faction and qualify"
      , description: "Every member at Platinum 3, one platform, a roster that locks at sign-up: how to recruit a Faction "
            <> "for the Marvel Rivals Championship and the way to Ignite."
      , published: "2026-09-30"
      , updated: "2026-10-21"
      , games: [ { handle: "marvel-rivals", title: "Marvel Rivals" } ]
      , html: markdownToHtml marvelRivalsChampionshipTeamText
      }
    , { slug: "marvel-rivals-ranked-with-friends"
      , heading: "Marvel Rivals team size, party size and playing ranked with friends"
      , title: "Marvel Rivals ranked with friends: party size and what ranks can play together"
      , description: "Marvel Rivals team size is six. Ranked with friends: any party size but five up to "
            <> "Grandmaster, duos above, and what ranks can play together."
      , published: "2026-10-21"
      , updated: "2026-10-21"
      , games: [ { handle: "marvel-rivals", title: "Marvel Rivals" } ]
      , html: markdownToHtml marvelRivalsRankedWithFriendsText
      }
    , { slug: "rocket-league-tournaments"
      , heading: "Rocket League tournament times, rules and finding a partner"
      , title: "Rocket League tournament times, rules and finding a partner"
      , description: "Every region's daily brackets in your own time, how long a run takes, what you need to "
            <> "enter, and why a party plays at its best player's rank: Rocket League's tournaments, and how to "
            <> "find a partner for them."
      , published: "2026-10-04"
      , updated: "2026-11-05"
      , games: [ { handle: "rocket-league", title: "Rocket League" } ]
      , html: markdownToHtml rocketLeagueTournamentsText
      }
    , { slug: "the-finals-ranked-with-friends"
      , heading: "How to play ranked with friends in The Finals"
      , title: "The Finals ranked with friends: who can queue together, and how to find a trio"
      , description: "A duo more than 10,000 RS apart can't queue, a trio can, and a party plays at its best player's rank: "
            <> "how ranked in The Finals treats friends, and how to find a steady third."
      , published: "2026-10-06"
      , updated: "2026-10-06"
      , games: [ { handle: "the-finals", title: "The Finals" } ]
      , html: markdownToHtml theFinalsRankedWithFriendsText
      }
    , { slug: "deadlock-ranked-with-friends"
      , heading: "Deadlock team size, party size and playing ranked with friends"
      , title: "Deadlock team size, party size and who can duo in ranked"
      , description: "A Deadlock team is six players, and a party of up to six plays Standard, but ranked takes "
            <> "only solos and duos one rank apart. Who can queue together, and how to find a duo."
      , published: "2026-10-07"
      , updated: "2026-10-20"
      , games: [ { handle: "deadlock", title: "Deadlock" } ]
      , html: markdownToHtml deadlockRankedWithFriendsText
      }
    , { slug: "rainbow-six-siege-ranked-with-friends"
      , heading: "How to play ranked with friends in Rainbow Six Siege"
      , title: "R6 ranked with friends: what ranks can play together in Siege, and how to find a stack"
      , description: "Since Ranked 3.0, a squad must be within three full ranks, two with a Diamond or Champion: "
            <> "who can queue together in Rainbow Six Siege, and how to find a stack in range."
      , published: "2026-10-15"
      , updated: "2026-10-15"
      , games: [ { handle: "rainbow-six-siege", title: "Rainbow Six Siege" } ]
      , html: markdownToHtml rainbowSixSiegeRankedWithFriendsText
      }
    , { slug: "overwatch-ranked-with-friends"
      , heading: "Overwatch team size, party size and playing ranked with friends"
      , title: "Overwatch ranked with friends: wide groups, party size and what ranks can play together"
      , description: "Overwatch team size is five. Ranked with friends: narrow and wide groups, what ranks can "
            <> "play together, and why a wide four can't queue."
      , published: "2026-10-21"
      , updated: "2026-10-21"
      , games: [ { handle: "overwatch", title: "Overwatch" } ]
      , html: markdownToHtml overwatchRankedWithFriendsText
      }
    , { slug: "valorant-ranked-with-friends"
      , heading: "Valorant team size, party size and playing ranked with friends"
      , title: "Valorant ranked with friends: what ranks can play together, five-stacks and party size"
      , description: "Valorant team size is five. Ranked with friends: what ranks can duo or trio, why four can't "
            <> "queue, and what a five-stack of any ranks costs."
      , published: "2026-10-21"
      , updated: "2026-11-16"
      , games: [ { handle: "valorant", title: "Valorant" } ]
      , html: markdownToHtml valorantRankedWithFriendsText
      }
    , { slug: "fncs-team"
      , heading: "FNCS 2027 is Trios: how to find a trio and qualify"
      , title: "FNCS 2027 is Trios: how to find a trio, who's eligible and when it should start"
      , description: "FNCS goes back to Trios in 2027. Who's eligible, why a trio can't sub or swap a player "
            <> "in the middle of a Major, when the season should start, and how to find two teammates now."
      , published: "2026-10-26"
      , updated: "2026-10-26"
      , games: [ { handle: "fortnite", title: "Fortnite" } ]
      , html: markdownToHtml fncsTeamText
      }
    , { slug: "league-of-legends-ranked-with-friends"
      , heading: "What ranks can duo in League of Legends, and playing ranked with friends"
      , title: "LoL duo restrictions: what ranks can duo in League, plus Flex and Ranked 5s"
      , description: "Who can duo in League's Solo/Duo, tier by tier, what Flex allows and why four can't queue it, "
            <> "and Ranked 5s for a five of any ranks."
      , published: "2026-11-03"
      , updated: "2026-11-03"
      , games: [ { handle: "league-of-legends", title: "League of Legends" } ]
      , html: markdownToHtml leagueOfLegendsRankedWithFriendsText
      }
    , { slug: "rocket-league-clubs"
      , heading: "How to join a Rocket League club, run one, and get a team into the RLCS"
      , title: "Rocket League clubs: how to join, make or leave one, and how to get into the RLCS"
      , description: "How Rocket League's in-game clubs work since the 2025 update, from invites to leaving as owner, "
            <> "and how a team of three gets into the RLCS's 2027 Club Championship."
      , published: "2026-11-05"
      , updated: "2026-11-05"
      , games: [ { handle: "rocket-league", title: "Rocket League" } ]
      , html: markdownToHtml rocketLeagueClubsText
      }
    , { slug: "dota-2-battle-cup"
      , heading: "How the Dota 2 Battle Cup works, and how to find a team for it"
      , title: "Dota 2 Battle Cup: times, tiers and how to find a team"
      , description: "Every Saturday in five divisions, eight-team brackets at your team's highest tier, "
            <> "and a ticket for every player without Dota Plus: how the Battle Cup works, and how to find a five for it."
      , published: "2026-11-05"
      , updated: "2026-11-05"
      , games: [ { handle: "dota-2", title: "Dota 2" } ]
      , html: markdownToHtml dota2BattleCupText
      }
    , { slug: "counter-strike-2-ranked-with-friends"
      , heading: "Counter-Strike 2 team size, party size and playing Premier with friends"
      , title: "CS2 Premier with friends: rating difference, party size and unranked friends"
      , description: "Counter-Strike 2 team size is five. Premier with friends: how far apart CS Ratings can be, "
            <> "what a five-stack allows, why an unranked friend can't join, and Prime."
      , published: "2026-11-05"
      , updated: "2026-11-05"
      , games: [ { handle: "counter-strike-2", title: "Counter-Strike 2" } ]
      , html: markdownToHtml counterStrike2RankedWithFriendsText
      }
    , { slug: "league-of-legends-clash"
      , heading: "How League of Legends Clash works, and how to find a team for it"
      , title: "LoL Clash: schedule, tiers, tickets and how to find a team"
      , description: "A monthly weekend bracket for teams of five, at a tier set mostly by your best player, "
            <> "with a ticket and SMS verification for every player: how League of Legends Clash works, "
            <> "and how to find a five for it."
      , published: "2026-11-05"
      , updated: "2026-11-05"
      , games: [ { handle: "league-of-legends", title: "League of Legends" } ]
      , html: markdownToHtml leagueOfLegendsClashText
      }
    , { slug: "valorant-premier"
      , heading: "How Valorant Premier works, and how to find a team for it"
      , title: "Valorant Premier: times, divisions, points and how to find a team"
      , description: "A weekly league for a team of five to seven, up to two matches a week in your zone's evening "
            <> "and a playoff for the teams that reach 600 points: how Valorant Premier works, when to be online, "
            <> "and how to find a team for it."
      , published: "2026-11-16"
      , updated: "2026-11-16"
      , games: [ { handle: "valorant", title: "Valorant" } ]
      , html: markdownToHtml valorantPremierText
      }
    , { slug: "apex-legends-ranked-with-friends"
      , heading: "Apex Legends squad size, party size and playing ranked with friends"
      , title: "Apex ranked with friends: rank difference, party size and solo queue"
      , description: "Apex Ranked is trios. A premade must be within two tiers and plays at its best player's RP, "
            <> "and Diamonds can party again: who can queue together, and how to find a squad in range."
      , published: "2026-12-02"
      , updated: "2026-12-02"
      , games: [ { handle: "apex-legends", title: "Apex Legends" } ]
      , html: markdownToHtml apexLegendsRankedWithFriendsText
      }
    , { slug: "dota-2-ranked-with-friends"
      , heading: "Dota 2 team size, party size and playing ranked with friends"
      , title: "Dota 2 ranked with friends: party MMR gap, party size and Immortal parties"
      , description: "Dota 2 Ranked takes parties of one to five, and the last MMR limit Valve published is 2,800. "
            <> "What Valve has said about the gap, who can't party with whom, and what every player needs first."
      , published: "2026-12-02"
      , updated: "2026-12-02"
      , games: [ { handle: "dota-2", title: "Dota 2" } ]
      , html: markdownToHtml dota2RankedWithFriendsText
      }
    ]
