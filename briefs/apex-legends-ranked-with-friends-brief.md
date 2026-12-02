# Content Brief: Apex Legends party size and playing ranked with friends

A game guide, the first for Apex Legends. It is a spoke of [join-an-esports-team-brief.md](join-an-esports-team-brief.md), like the other ranked briefs. It covers what decides whether friends can queue Apex's Ranked together:

- squad size: Ranked is trios, a premade is two or three, and the game fills the rest
- what a player needs first: Account Level 20
- the party rule: every premade squadmate within two tiers, and what that allows from each tier
- how the game matches a premade: at its highest player's RP, and what that does to a lower friend's entry cost
- the 2026 tests (one tier, solo queue for Diamond and up), dated, and that neither was kept
- separate ranks per platform, and crossplay
- splits and resets, which move a squad's ranks apart and back
- partying with cheaters

Apex Legends is already on the site, so the guide goes out once it's written, and the join guide then links here.

**When to write it.** GUIDES.md says to wait for Season 32's notes, and the recheck on 2026-12-02 supports that. Season 32 ("early 2027") replaces Rookie with Iron and adds Emerald and Grandmaster, so the guide's one table changes with it, and EA hasn't said whether the premade rule changes with the Open and Pro-Am leagues. Meanwhile the pages that rank today already give the two-tier rule correctly (see Why this topic). Written now, the guide adds little and needs rewriting within weeks; written on Season 32's notes, it answers questions nobody has answered yet. Keep this brief, and recheck its facts against Season 32's notes before writing.

Prepared 2026-11-28 in a cloud session; rechecked and rewritten 2026-12-02 on the user's computer. Evidence comes from:

- Google autocomplete for 21 Apex seeds, by `suggest-apex.mjs` in the planning scripts' folder (the same endpoint and parameters as the other briefs: `client=firefox&hl=en&gl=us`), 2026-12-02
- Search Console, September to November 2026: only LFG and team-finder queries reach the Apex feed ("apex lfg", "apex legends lfg", "apex team finder", "ranked apex lfg"). No question about ranked parties reaches the site. Figures are in GUIDES.md.
- EA Help's [How Apex Legends Ranked works](https://help.ea.com/en/articles/apex-legends/ranked/) (dated 3 November 2026 in Google's results, "Updated 4 weeks ago" on 2026-12-02), [game modes](https://help.ea.com/en/articles/apex-legends/game-modes/), [cross-play](https://help.ea.com/en/articles/apex-legends/add-friends-cross-play/), [Cross Progression](https://help.ea.com/en/articles/apex-legends/cross-progression/) and [play by the rules](https://help.ea.com/en/articles/apex-legends/play-by-the-rules/), read in Chrome and as full text with curl
- EA's news posts on Ranked and matchmaking from November 2025 to November 2026, and every season's patch notes from Overclocked (Season 29) to Cipher (Season 31), full text with curl, every quote checked word for word. EA's news list has nothing newer than 5 November.
- EA's [@ApexLiveComms](https://x.com/ApexLiveComms) on X, EA's account for live status and test announcements, which dates the 2026 tests. Its posts to 1 December 2026 and EA's forum Game Info Hub to 26 November were read in Chrome; neither has a Ranked or premade change since the Cipher notes.
- Google's results pages and AI Overviews for "apex rank difference party", "apex ranked party restrictions" and "what ranks can play together apex", in Chrome on 2026-12-02, and the ranking pages opened
- TeamTavern's posts, from the production backup of 5 November 2026

## Why this topic

- **The pattern that works.** Guides that answer how a game's ranked mode treats friends rank at 4–8 within days.
- **Autocomplete asks exactly this.** "apex rank difference" gives ten suggestions, among them "party", "queue", "tier difference", "max rank difference", "2 rank difference", "max 2 rank difference", "ranked level difference" and "rank tier difference bug". "apex ranked party" gives "restrictions", "rules" and "difference"; "apex ranked with friends" gives "playing with friends", "queue with friends", "cant play ranked with friends" and "who can i play with"; "apex ranked duo" gives ten, from "is there apex ranked duos" to "did apex remove ranked duos" and "duo restrictions". "apex ranked solo queue" gives "test", "diamond", "end" and "end date"; "can you play apex ranked with" gives "pc and console" and "crossplay"; "what ranks can play together apex" gives a "2026" variant. Season 32 is already searched: "apex season 32 ranked changes", "did apex add emerald rank".
- **The ranking pages are now mostly right.** On 2026-12-02, Google's AI Overview for all three queries gives the two-tier rule from EA's help page, and for "what ranks can play together apex" it gives a tier-by-tier list much like this brief's table. EA's help page ranks first or second. [LFCarry](https://lfcarry.com/guides/apex-legends-ranks) (updated 21 November) gives the rule, EA's example and that the 2026 tests ended; [BoostRoyal](https://boostroyal.com/apex-ranked-rules) ("last reviewed" 18 November) gives the rule, matching at the highest RP, and that premade squadmates count at the highest RP for Squad Tier. What's still wrong in the results:
  - Fandom's Ranked Leagues page, in its snippets: "within three ranked tiers", and "Platinum tiers and above can now only party within one tier"
  - Facebook's generated answers and group posts from May 2026: one tier, which was the test
  - AM Boosting (May 2025): a Gold I "cannot team up with" Diamond II; the URL now answers 404
  - a Steam discussion of June 2026, during the test: one tier
  - Esports Tales (28 October 2026): "Ranking difference restrictions for 3 stack premades has been removed"

  The old EA help URL (`help.ea.com/en/help/apex-legends/apex-legends/apex-legends-ranked-mode`) now redirects to the current page, so EA's own "three ranks" copy is gone. [pley.gg](https://pley.gg/apex-legends/respawn-restricts-apex-legends-ranked-premade-skill-gaps-in-new-matchmaking-test/) (19 May 2026) is news of the one-tier test, accurate for its date. No Dot Esports page giving three tiers turned up; Dot Esports' [interview with Respawn](https://dotesports.com/apex-legends/news/respawn-entertainment-interview-ranked-changes-roadmap-scott-rudi-apex-legends) (9 November) says nothing about premades.

  So the rule alone is no longer the edge it looked like on 28 November. What the pages that rank don't have: what queueing with a higher friend costs the lower one, the tests with their dates, and the platform question. After Season 32 they'll all be out of date at once.
- **The year was confusing for players.** EA tested a one-tier limit from 19 May to 23 June and solo queue for Diamond and up from 30 June to 13 July, and on 30 September said neither would be kept. A player who stopped in the summer may still think either one applies.
- **A detail other pages miss or get wrong:** a premade counts at its highest player's RP for matchmaking and for the Squad Tier that decides Challenger and Goliath matches, but each player's entry cost is set by their own rank. So a lower friend plays the higher friend's lobbies at their own entry cost, without the Challenger discount they'd get on their own.
- **Apex is a feed without a guide.** It had 7 active posts on 9 October (SUBREDDITS.md) and 20 player posts updated in the 30 days before the 5 November backup. Since 2022, 1,145 of the site's 1,438 Apex player posts tick "Ranked".

**Why not the ALGS.** The Challenger Circuit is a separate guide, best written once Year 7's rules are out, after the Championship in Sapporo (28–31 January 2027). This guide links the join guide's Apex section for it.

## Template

**Recommended**: `how-to-guide`, as the other ranked guides. The reader has just failed to queue with a friend, or wants to know before they try. What sets the guide apart:

- the two-tier rule, from EA's current help page, with a table of who each tier can queue with (Season 32's tiers, if written after it)
- the 2026 tests, dated from EA's own posts, and that neither stands
- what queueing with a higher friend costs: their lobbies, your own entry cost, no Challenger discount
- separate ranks per platform, which decide which of a friend's two ranks counts

## Target keywords

- **Primary:** apex ranked with friends, apex rank difference party, apex ranked party restrictions, what ranks can play together apex
- **Secondary:**
  - apex rank tier difference, apex max rank difference, apex 2 rank difference, apex max 2 rank difference, apex rank difference queue
  - apex ranked party rules, apex ranked party difference, apex ranked restrictions, apex ranked queue restrictions
  - apex cant play ranked with friends, can you play apex ranked with friends, apex ranked queue with friends, apex ranked who can i play with
  - is there apex ranked duos, can you play apex ranked duos, did apex remove ranked duos, apex ranked duo restrictions
  - apex ranked solo queue, apex ranked solo queue test, apex ranked solo queue end date, apex ranked solo queue diamond
  - apex ranked level requirement, what level to play apex ranked
  - can you play ranked apex with pc and console, apex ranked crossplay, is apex ranked always crossplay
  - apex ranked entry cost, apex goliath match
  - after Season 32: apex season 32 ranked changes, apex emerald rank

## Search intent

Mostly a player whose matchmaking just failed with a friend, or who's about to try: can we queue together, and if not, why? Second, a player who heard about solo queue for Diamond and up and wants to know whether it's still on. Third, a player on console whose friend plays on PC. The guide answers each in its first lines and in the FAQ, then sends the reader to find players within two tiers.

## Recommended title

- **heading (H1):** Apex Legends squad size, party size and playing ranked with friends
- **title:** Apex ranked with friends: rank difference, party size and solo queue
- **slug:** `apex-legends-ranked-with-friends`. It matches the sibling ranked guides, and it still fits after Season 32 changes the ranks.

## Meta description

Apex ranked is trios. A premade squad must be within two tiers, is matched at its best player's RP, and can queue at Diamond and above again: who you can play with.

(The final text gets checked for length against the siblings in `Guides.purs`.)

## TL;DR draft (In short)

- Ranked is played in squads of three. You can queue alone or as a premade of two or three, and the game fills the empty places. There is no Ranked Duos.
- Every player in a premade must be within two tiers of every other. A Bronze player can queue with Rookie, Bronze, Silver and Gold, but not Platinum or higher.
- A premade is matched at its highest player's RP. A Gold player queueing with a Diamond friend plays Diamond lobbies, still pays Gold's entry cost, and doesn't get the discount a Gold squad gets in a much higher lobby.
- In 2026, EA tested a one-tier limit (19 May to 23 June) and solo queue for Diamond and above (30 June to 13 July). On 30 September it said neither would be kept.
- Your rank is separate on each platform. Ranked needs Account Level 20.

## Information gain

- The rule quoted from EA's current help page, with its example, turned into a full table: from each tier, who you can queue with. Rookie to Master, with Predator as the top of Master. (Google's AI Overview now gives a similar list, so the table isn't the edge on its own.)
- The 2026 tests, dated from EA's own posts: the one-tier limit live on 19 May "until the end of the split (June 23rd)"; solo queue announced for 9–23 June, postponed, and run from 30 June to 13 July "or until we have gathered enough data"; both dropped on 30 September ("we are not making the one-tier restriction permanent"; "We are not rolling out the solo queue experiment as a permanent requirement").
- What a higher friend costs, put right: the help page matches a premade "using the highest RP value", and the Cipher patch notes count "all premade squadmates' RPs" at the highest one's for Squad Tier, which decides Challenger (−30%) and Goliath (+50%) matches. But "Match entry cost depends on the rank you're currently in", so each player pays their own tier's base cost. The lower friend plays harder lobbies and, matched at the higher RP, misses the Challenger discount. The lobby shows a "Matchmaking Tier" label, "the rank at which we are attempting to matchmake you" (Cipher).
- Why premades are matched this way, in EA's own numbers (30 September): a premade duo with a solo wins 19% more often than three solos, a full premade 17% more often, and 85% of Masters squads are premade trios. Solo players are split by RP into thirds of a 60-player pool, one from each third to a squad. LFCarry already quotes the win rates; the squad-building rule is the new part.
- Ranks are kept per platform (EA Help), so a friend who plays on both PC and console has two ranks, and only the platform's rank they're playing on matters. The last part is inferred, hedged.
- The split reset table, which shows how two friends a tier apart at the end of split one can land a tier closer: Diamond II and I both reset to Platinum II.
- What Season 32 changes (Iron, Emerald and Grandmaster, an Open League and a Pro-Am League), and what it does to premades, once EA says.

## Content outline

### Introduction (~110 words)

Lead with the answer: a premade squad in Apex Ranked must be within two tiers, so Gold can queue with Silver to Diamond, and it's matched at its best player's RP. EA's 2026 tests of a one-tier limit and of solo queue for Diamond and up are over. Then "This guide is for …", "It covers …", and the link to every game's team format.

### In short

As above.

### H2: Squad size and who can play Ranked

Cover image. Ranked is a Core mode: squads of three, 20 squads to a match (EA Help's scoring section: "out of the 20 teams"). Queue alone, or as a premade of two or three, and the game fills the empty places with players who queued alone. EA's list of modes has no Ranked Duos; Duos is an unranked mode (EA's posts of November 2025 and June 2026 both name it). Every player needs Account Level 20. The Ranked Roadmap (20 October) removed the Road to Ranked challenges and moved access "back to only requiring Account Level 20", and says EA "will continue to explore the specific level threshold".

### H2: How far apart a premade can be

EA's rule, quoted: "All players in a premade Ranked squad have to be within two ranks of each other. If they aren't, matchmaking will fail." "Ranks" here means tiers, as EA's own example shows: "A Bronze player can play with Rookie, Bronze, Silver, and Gold players, but can't play with anyone ranked Platinum or higher." Divisions don't matter: Gold IV and Diamond I are two tiers apart.

The guide's one table: each tier, the tiers it can queue with.

| Your tier | Can queue with |
|---|---|
| Rookie | Rookie, Bronze, Silver |
| Bronze | Rookie to Gold |
| Silver | Rookie to Platinum |
| Gold | Silver to Diamond |
| Platinum | Gold to Master |
| Diamond | Platinum to Master and Predator |
| Master and Predator | Platinum to Master and Predator |

The Bronze row is EA's own example; the rest applies the same rule. Predator is a title within Master, "the top 750 players per platform in the Master rank", so the guide treats it as Master. Hedge that EA's example covers only Bronze. In a trio the rule applies to every pair, so the lowest and highest must be within two tiers.

Then the tests: a one-tier limit from 19 May to 23 June ("Players can only join premade squads containing squadmates with a differential of ONE Ranked tier (down from two)", @ApexLiveComms), and solo queue for Diamond and above from 30 June to 13 July ("players ranked Diamond or higher will be unable to matchmake as premade squad in into Ranked"). On 30 September EA said it wasn't making either one permanent. The post names the standing rule too: the one-tier limit wasn't worth it for "everyone else who was used to playing with friends within two rank tiers from them". It also says "That does not mean solo queue experiments are dead", and that what it carries forward is the aim "without taking away your ability to play with your friends". The help page warns that "Matchmaking rules can change during temporary tests", so the guide says to check EA's latest notes when a queue fails unexpectedly.

### H2: What playing with a higher friend costs

The help page: "You'll be matched against other squads using the highest RP value in your premade squad." The lobby's Matchmaking Tier label shows the rank the game is matching the squad at. The Cipher patch notes then compare squads: Squad Tier is the average of the squad's RP, but premade squadmates count as the highest one's RP, and a non-premade teammate counts at their own. Squad Tier against the Lobby Tier, the median of all Squad Tiers, decides the match type: two or more tiers below is a Challenger match, which costs 30% less; two or more tiers above is a Goliath match, which costs 50% more. The base entry cost is each player's own rank's, from the help page: Rookie 0, Bronze 10, Silver 20, Gold 38, Platinum 48, Diamond 65, Master and Predator 90 RP. So a lower friend plays the higher friend's lobbies at their own cost, and since the squad counts at the higher RP, rarely as a Challenger. Each player scores their own RP from placement, kills, assists and participations, so a lower friend can still climb, but plays harder lobbies to do it. Demotion protection's three shields apply to each player.

From Season 32 the scoring changes: entry cost rises by division, kills count for the whole team, and assists and participations go (Ranked Roadmap). The guide gives Season 31's scoring only if written before Season 32.

### H2: Splits, resets and staying within two tiers

Ranks reset twice a season, at its start and at split two. At a season's start each player is placed by their hidden Ranked skill, so two friends who finished together can start further apart. The split two reset table, from the help page, brings Diamond and Master down into Platinum, which can bring a squad back within two tiers. Season 31 began on 3 November. EA hasn't published split two's date; Season 29's began seven weeks in (23 June) and Season 30's six weeks in (15 September), but the guide doesn't guess.

Season 32, "in early 2027", replaces Rookie with Iron, "treated like a standard rank for all players", adds Emerald between Platinum and Diamond as "the new threshold between Open and Pro-Am Leagues", and adds Grandmaster at the top, with Predator going to the top 750 of Grandmaster at the season's end. The Pro-Am League is Diamond, Masters and Grandmasters, and Masters gains four divisions. The roadmap says nothing about premades, and calls itself not "everything". If two tiers still holds, Emerald means a Platinum player reaches Diamond but no longer Master; the guide says so only once EA's Season 32 notes confirm the rule.

### H2: Platforms and crossplay

- Ranked progress is kept per platform: "you could be Bronze rank on one platform but Gold on another"; PS4 and PS5 count as one platform. Two friends compare the ranks on the platforms they'll play on.
- Crossplay is on by default on every platform. A console player can turn it off, and then plays only with players on the same platform who have also turned it off. A PC player can't turn it off.
- Which lobbies a mixed PC and console premade gets is left out. The only statement is a Respawn engineer's in 2020, before crossplay launched ([GamesRadar](https://www.gamesradar.com/you-will-only-be-in-pc-crossplay-lobbies-if-you-have-a-pc-player-on-your-team-says-apex-legends-dev), 25 July 2020: "You will only be in PC crossplay lobbies if you have a PC player on your team"). EA's own test of 7 October to 3 November 2026 made "cross-play … the default option for all players, on all consoles in the US-West servers", which suggests console players aren't always matched across platforms, but EA hasn't said how lobbies mix platforms.
- Ranked Ladders need crossplay on. EA ends weekly Ladders with Season 32.

### H2: Who you queue with matters

EA's rules: "Intentionally partying up with cheaters in matches to boost your rank or help complete challenges counts as cheating", and partying with confirmed cheaters "for multiple matches in a period of time" can get you banned. Queue with people you know. This answers the boosting questions the two-tier rule exists for: EA says the rule is there "to prevent boosting".

### H2: Finding a squad in range

Recruit within two tiers of everyone, with a tier to spare, since a reset or a bad week moves ranks. Roles: the seed's Fragger and Support, and whether you can lead. Say which you play. Platform: say yours; about half of the site's Apex player posts are on console. **Post on TeamTavern:** pick your "Rank" (divisions included, "Gold II"), your "Role", "In-game leader" if you call, your "Platform", "Ranked" under "Looking for", and your EA ID, plus Discord, Steam, PSN, Xbox gamertag or Nintendo friend code as fits. A group post gives a rank range, and a range more than two tiers wide can't queue as one premade; 9 of the 108 Apex group posts that give a range ask for one (backup of 5 November 2026). Feed link: `[Apex Legends players and groups on TeamTavern](/games/apex-legends)`.

### FAQ (6)

- **What is the rank difference limit in Apex ranked?** Two tiers, from every squadmate to every other, whatever the division.
- **Can Diamond players play ranked with friends in Apex?** Yes. Solo queue for Diamond and above was a test from 30 June to 13 July 2026, and EA said on 30 September it wasn't keeping it.
- **Is there ranked duos in Apex?** No. Ranked is trios. A duo can queue as a premade of two, and the game adds a third.
- **Why can't I play ranked with my friend in Apex?** More than two tiers apart, under Level 20, or the ranks on the platforms you're playing on are further apart than the ones you compared.
- **Can you play Apex ranked with PC and console friends?** Yes, with crossplay on, which it is by default. Your ranks are separate on each platform.
- **Does playing with a higher-ranked friend cost more RP?** Your entry cost is still your own rank's, but your premade is matched at your friend's RP, so you play harder lobbies and rarely get the Challenger discount.

### Conclusion: Find your trio (~90 words)

Three or four bullets: within two tiers of each other; a premade plays at its best player's rank; ranks are per platform; queue with people you trust. Then the call to post and the feed link. The Discord server at `discord.gg/apexlegends` calls itself "Official community run, developer supported", and EA's pages don't link it; the user counts it as the game's official Discord, so the section names it.

## Facts, with sources

EA's news posts answer at `https://www.ea.com/games/apex-legends/apex-legends/news/<slug>`; the shorter `/games/apex-legends/news/<slug>` redirects there. Every link below answered 200 on 2026-12-02.

| Fact | Source | Date |
|---|---|---|
| "You need to be at least Level 20 to play." | [How Apex Legends Ranked works](https://help.ea.com/en/articles/apex-legends/ranked/) | 3 Nov 2026 |
| "All players in a premade Ranked squad have to be within two ranks of each other. If they aren't, matchmaking will fail. This happens to prevent boosting and help keep the competition fair." | same | same |
| "Rank restrictions apply to all premade squads, including Duos and Trios. You'll be matched against other squads using the highest RP value in your premade squad." | same | same |
| "A Bronze player can play with Rookie, Bronze, Silver, and Gold players, but can't play with anyone ranked Platinum or higher." "Matchmaking rules can change during temporary tests." | same | same |
| "Matchmaking is based on your current Ranked Points (RP)." | same | same |
| Ranks Rookie to Master; "Apex Predators are the top 750 players per platform in the Master rank." Four divisions per rank. | same | same |
| Ranked progress per platform: "you could be Bronze rank on one platform but Gold on another"; PS4 and PS5 one platform | same | same |
| "Match entry cost depends on the rank you're currently in"; Rookie 0, Bronze 10, Silver 20, Gold 38, Platinum 48, Diamond 65, Master/Predator 90 RP; two tiers below the median "pay less", above "pay more" | same | same |
| Resets "twice per Season"; split two reset table (Diamond II and I to Platinum II 10000 RP; Master and above to Platinum I 11000 RP, and so on) | same | same |
| Season start placed by hidden Ranked skill; new players by Unranked Trios skill | same | same |
| Ranked Ladders: "You must have cross-play turned on", "with or without a squad" | same | same |
| "out of the 20 teams that entered the game" | same | same |
| Ranked and Unranked are Core modes; no Ranked Duos listed | [Every Apex Legends game mode](https://help.ea.com/en/articles/apex-legends/game-modes/) | about May 2026 |
| "Cross-play is turned on automatically"; "You can't turn cross-play off if you play on PC"; disabled, "you'll only be able to play with players on the same platform who have also disabled cross-play" | [How to add friends for cross-play](https://help.ea.com/en/articles/apex-legends/add-friends-cross-play/) | updated 2 Dec 2026 |
| "Intentionally partying up with cheaters in matches to boost your rank or help complete challenges counts as cheating"; partying with confirmed cheaters "for multiple matches in a period of time" may bring a ban | [Play by the rules](https://help.ea.com/en/articles/apex-legends/play-by-the-rules/) | about Sep 2026 |
| Squad Tier "calculated from the average RP of each squadmate, though all premade squadmates' RPs are treated as equal to the value of the highest squadmate's RP within their premade group"; "A player who is not a part of your premade will have no RP adjustment"; Challenger −30% and Goliath +50% at 2+ tiers from the Lobby Tier, "the median of all Squad Tiers"; lobby label for "your Matchmaking Tier, the rank at which we are attempting to matchmake you"; "Season 31 begins on November 3rd"; Ladders listed to 13 December, "coming later this split" | [Cipher Patch Notes](https://www.ea.com/games/apex-legends/apex-legends/news/cipher-patch-notes) | 2026-11-02 |
| The notes' "Standard Match" image: Squad Tier Platinum, Lobby Tier Platinum, a Diamond III player in the first slot, "ENTRY COST: 65 RP". Its alt text calls it a Platinum match; 65 RP is Diamond's own cost, so it agrees with the help page's table. | same | same |
| Road to Ranked removed, "access to Ranked will move back to only requiring Account Level 20"; Season 32 "in early 2027": Iron, Emerald, Grandmaster, Open League and Pro-Am League (Diamond, Masters, Grandmasters); entry cost by division; team kills, assists and participations removed; "Weekly Ladders are going away as of S32" | [Ranked Roadmap](https://www.ea.com/games/apex-legends/apex-legends/news/ranked-roadmap-31-32) | 2026-10-20 |
| One-tier test announced for "tomorrow, May 19th, at 10am PT"; live that evening: "Players can only join premade squads containing squadmates with a differential of ONE Ranked tier (down from two)", "until the end of the split (June 23rd)" | [@ApexLiveComms](https://x.com/ApexLiveComms/status/2056425457906819175), [and](https://x.com/ApexLiveComms/status/2056881179257983214) | 2026-05-18, 05-19 |
| Solo queue announced "From June 9th to June 23rd"; postponed ("Test Date Change", 8 June); "will start on June 30th at 10am PT and run until July 13th, or until we have gathered enough data" | [@ApexLiveComms](https://x.com/ApexLiveComms/status/2057226332136976524), [and](https://x.com/ApexLiveComms/status/2069828223748419969) | 2026-05-20, 06-24 |
| "we limited squad-ups to 1 tier above or below your rank, instead of 2"; "Later on in Season 29, in all regions, Ranked will be solo-queue only for all players Diamond and above", "a two-week window" | [Matchmaking Tests Update](https://www.ea.com/games/apex-legends/apex-legends/news/overclocked-matchmaking-update) | 2026-06-08 |
| Season 29 split two began 23 June; Season 30 began 4 August, its split two 15 September | [Overclocked Midseason](https://www.ea.com/games/apex-legends/apex-legends/news/overclocked-midseason-patch-notes), [Marked](https://www.ea.com/games/apex-legends/apex-legends/news/marked-patch-notes), [Marked Midseason](https://www.ea.com/games/apex-legends/apex-legends/news/marked-midseason-patch-notes) patch notes | 2026 |
| "In Season 29, we ran two matchmaking tests — 1-Tier Premade Restrictions and Diamond+ Solo-Queue-Only" | [Marked Patch Notes](https://www.ea.com/games/apex-legends/apex-legends/news/marked-patch-notes) | 2026-08-03 |
| "we are not making the one-tier restriction permanent"; players were "used to playing with friends within two rank tiers from them"; "We are not rolling out the solo queue experiment as a permanent requirement for high-skill lobbies. That does not mean solo queue experiments are dead."; premade duo plus solo wins "19% more often", full premade "17% more often", "85% of Masters squads are premade three-stacks"; the matchmaker "pulls 60 available players of similar RP into a lobby, sorts everyone by RP, and splits that list into thirds. Each squad gets one player from the top third, one from the middle, and one from the bottom." | [Breaking Down Matchmaking Test Results](https://www.ea.com/games/apex-legends/apex-legends/news/matchmaking-test-results) | 2026-09-30 |
| Cross-play test: "enabling cross-play as the default option for all players, on all consoles in the US-West servers", 7 October "until the season ends on November 3rd" | [@ApexLiveComms](https://x.com/ApexLiveComms/status/2107521385044345108) | 2026-10-06 |
| Masters matched only with Masters and Diamond for "just under two weeks at the end of Split 2" (a matchmaking test, not a party rule); "we are currently choosing to not split out premades and solo queuers"; a section on Duos BR | [Matchmaking Test Update](https://www.ea.com/games/apex-legends/apex-legends/news/amped-matchmaking-update) | 2025-11-26 |
| "You will only be in PC crossplay lobbies if you have a PC player on your team," a Respawn engineer, on TikTok | [GamesRadar](https://www.gamesradar.com/you-will-only-be-in-pc-crossplay-lobbies-if-you-have-a-pc-player-on-your-team-says-apex-legends-dev) | 2020-07-25 |

## Unconfirmed, kept out or hedged

- **The table beyond Bronze.** EA gives one example. The other rows apply its stated rule; hedge with one sentence.
- **Whether Predator counts as its own tier** for the party check. EA calls it a title within Master; the table treats it so. Hedged.
- **Which rank counts for a player who plays on two platforms.** Ranks are per platform; that the check uses the rank of the platform being played on is inferred. Hedged.
- **Which lobbies a mixed PC and console premade gets.** Only the 2020 statement, and EA's October 2026 test suggests console matchmaking has changed since. Left out.
- **When the one-tier test actually ended.** Announced to run to 23 June; no post says it ended early or ran on. The guide gives the announced dates.
- **Split two's date in Season 31.** Not published by 2 December. Not stated.
- **Season 32's effect on premades.** Not announced. The guide waits for it, or says so and names the recheck.
- **Abandon penalties for a party.** Not researched; left out.

## What needs the game client

Everything else was checked on 2026-12-02. These need someone in the game:

- **The rule today.** Queue a premade two tiers apart (should work) and three apart (should fail), and note the message the game shows.
- **The edges of the table.** Rookie with Silver and with Gold; Platinum with Master; Diamond with Predator.
- **Entry cost in a mixed premade.** In a Gold and Diamond premade, the Gold player's entry cost on the Waiting for Players screen should be Gold's 38 RP, not Diamond's 65; and the lobby's Matchmaking Tier label.
- **No Ranked Duos** in the mode selector, and Level 20 with no Road to Ranked challenges.
- **A PC and console premade:** whether it can queue Ranked, and which lobby it lands in.

## Adding TeamTavern's data

From the production backup of 5 November 2026, restored into a scratch database:

- 1,145 of 1,438 Apex player posts and 94 of 126 group posts tick "Ranked" (all posts since 2022). Worth a line: ranked is what the site's Apex players come for.
- 108 group posts give a rank range; 73 ask for a single tier, and 9 span more than two tiers, which no premade can queue as one squad. Worth a line in the recruiting section.
- Platforms of player posts: PC 718, PlayStation 527, Xbox 175, Switch 20. About half are on console, which backs the platform section.
- Ranks of player posts: Diamond and above 285 of 1,167 (Diamond 223, Master 56, Apex Predator 6). Not worth a line.

Rerun the counts on the latest backup before writing; the queries are `%LOCALAPPDATA%\Temp\apex\posts.sql` and `ranges.sql`.

## Internal links

- Opening paragraph: every game's team format, `/guides/join-an-esports-team#your-games-team-format`
- The closing section: the join guide's Apex section, for the Challenger Circuit (`/guides/join-an-esports-team#apex-legends`)
- **Join guide:** the Apex H3 gains the ranked sentence the siblings have: "Most trios start in Ranked, where a premade of two or three must be within two tiers and is matched at its best player's rank. [Apex Legends squad size, party size and playing ranked with friends](/guides/apex-legends-ranked-with-friends) covers who can queue together and how to find a squad in range." Its `updated` moves.
- **Make guide:** no change. It doesn't link the ranked guides, and its Apex row is the Challenger Circuit's.

## Trust signals and schema

Organisation as author, Article JSON-LD as the siblings have, `games` naming `apex-legends` so the cover shows in the list and on shared links.

## Keeping it current

Recheck when:

- Season 32 arrives in early 2027, with its new ranks and leagues: the table's tiers change, the scoring paragraph changes, and possibly the premade rule
- @ApexLiveComms announces another Ranked test, especially solo queue at the top ranks
- the help page's "Why can't I join a friend's party?" section changes

## Implementation

As the skill sets out: the guide in `Server/Guide/apex-legends-ranked-with-friends.md`, registered in `Guides.js` and `Guides.purs`, the join guide's Apex H3, a test in `guides.spec.ts`, and the slug in `crawlers.spec.ts`, `accessibility.spec.ts`, `phone.spec.ts` and `screenshots.mjs`. The guide's one table is who each tier can queue with.
