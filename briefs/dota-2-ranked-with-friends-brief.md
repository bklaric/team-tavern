# Content Brief: Dota 2 party size and playing ranked with friends

The second guide for Dota 2, after the Battle Cup. It is a spoke of [join-an-esports-team-brief.md](join-an-esports-team-brief.md), like the other ranked briefs. It covers what decides whether friends can queue Dota's Ranked together:

- party size: one to five, and how a party queues for Ranked Roles, now the only standard ranked mode
- what every player in the party needs first: unranked hours, a phone number, and a behaviour score and record that keep them out of low priority
- how far apart a party's MMR can be: the refusal, the warning, the only number Valve has published, and what players report it is today
- the players who can't party with everyone: Immortals, who party only with Divine and Immortal, and those above 8,500 MMR, who can't party at all
- how a party is matched and what a win or a loss does to each player
- what one player's abandon does to the whole party
- where a group too far apart plays instead: unranked, Turbo and the Battle Cup

Dota 2 is already on the site, so the guide goes out once it's written, and the join guide then links here.

Prepared 2026-11-28 in a cloud session, and rechecked and rewritten 2026-12-02 on the user's computer. Evidence comes from:

- Google autocomplete for 24 Dota seeds, fetched from `suggestqueries.google.com` with `hl=en&gl=us`, the endpoint the planning folder's suggest scripts use (`suggest-dota-ranked.mjs`)
- Search Console, September to November 2026
- Google's results page and AI Overview for three party-gap queries, loaded in Edge on 2026-12-02
- the client's own text: `dota_english.txt` from SteamDB's [GameTracking-Dota2](https://github.com/SteamDatabase/GameTracking-Dota2) on `master` (build 6995, 24 November 2026), and the client binary's string list `client_strings.txt` beside it, for which messages the client still uses. Strings are dated from the history of GameTracking-Dota2 and, for February 2023 to October 2026, when GameTracking didn't extract the file, of dotabuff's [d2vpkr](https://github.com/dotabuff/d2vpkr).
- every Valve announcement and update note for Dota 2 on Steam (1,561 from Valve's four feeds, 2012 to 24 November 2026), through the Steam news API, searched for party, spread, MMR, Immortal, role queue, phone, hours, behaviour score, abandon and low priority. Each one the brief cites was opened at its link, and its quotes found there.
- Valve's patch pages on dota2.com for 2025 and 2026 (Spring Forward 2025, Largo, Wandering Waters, Dark Carnival, Summer Scrub 2026, 7.41, 7.42) and the gameplay datafeed for 7.40c to 7.42a, read in Edge. Only the Summer Scrub has a matchmaking section.
- the pages that rank for the party gap (teamsmurf's three, Fandom, Liquipedia, Dot Esports, SteelSeries, Esports Insider, Sportskeeda), read in Edge or with curl
- players' reports, read and never cited: Reddit threads from 2021 to 2026 and Valve's [Dota2-Gameplay issue tracker](https://github.com/ValveSoftware/Dota2-Gameplay/issues)
- TeamTavern's posts from the production backup of 5 November 2026
- GUIDES.md, and the Battle Cup brief's facts on calibration and the unranked hours

## Why this topic

GUIDES.md set Dota's party gap aside as "not a topic", because Valve publishes no current number and third parties disagree. The guide doesn't stand on a current number. It stands on what Valve has said and dated, the client's own messages, and what players consistently report, and that is enough to be right where every ranking page is wrong:

- **The pattern that works.** Guides that answer how a game's ranked mode treats friends rank at 4–8 within days.
- **Autocomplete asks exactly this, in Dota's own words.** "dota 2 party mmr" gives ten: "gap", "max difference", "difference", "too far apart", "range", "mmr party limit", "party ranked mmr difference", "solo vs party mmr", "solo and party mmr". "dota 2 party ranked" adds "ranked party of 4", "party limit", "party queue" and "party size"; "dota 2 rank difference" adds "party", "queue", "max rank difference" and "ranked max mmr difference"; "dota 2 mmr difference party" gives "2025". "dota 2 immortal party" gives "immortal party queue", "immortal rank party" and "immortal draft party". The unlock: "dota 2 ranked 100 hours", "unlock ranked 100 hours", "can t play ranked after 100 hours", "how to play ranked dota 2 without 100 hours", "requirements to play ranked dota 2". New since the cloud session: "dota 2 ranked classic removed", "ranked classic vs roles", "role queue tokens", "how to get role queue tokens", "dota 2 max mmr now".
- **What ranks is wrong, and wrong in a way the guide can explain.** Google's AI Overview for "dota 2 party mmr max difference" says "around 2,500 MMR (historically cited around 2,800 MMR before tightening)"; for "dota 2 ranked party mmr difference", "roughly 2,500 MMR in 2026 updates". It takes the 2,500 from teamsmurf (Google dates it 11 August 2026), which takes it from Fandom's Matchmaking page ("Parties with members whose MMRs are 2500 or more apart are unable to queue for ranked matches", unsourced). teamsmurf's party MMR page (updated August 2026) gives a "+-1 medal" rule instead, and older pages repeat 2,000. Valve has published one number: on 10 October 2019 it cut "the acceptable MMR spread within a party from 2800 to 2000", and reverted the cut "on Friday", 11 October. No Valve post since gives a number, and no Valve post or patch page has tightened it.
- **Players' reports agree with Valve's 2019 number.** In December 2021, two friends 2,820 apart were refused and 2,800 apart allowed. In February and March 2025 players give 2,800, and one Divine 5 queued with an Archon 4 "on the maximum limit". In September 2025 one player was refused with a friend about 2,800 below and allowed with one 1,900 below. None reports a smaller limit except where an Immortal was in the party.
- **The top of the ladder has rules nobody puts beside the gap.** The 2019 rule that an Immortal parties only with Divine and Immortal players is still what players meet: in March 2025 an Immortal at 5,600 was refused with a Divine 1 friend at 4,600, 1,000 apart. And since 19 March 2025, a player above 8,500 MMR "cannot queue for ranked matches as a member of a party" (Valve). The client's message for it, "Party members' MMR is too high to play ranked modes as a party.", first appears in the build of 20 March 2025.
- **2026 changed ranked under the pages' feet.** Valve's Summer Scrub update of 30 July 2026 removed Ranked Classic and Random Draft from Ranked, so a party now plays Ranked Roles, and capped MMR at 9,500. No page on the party gap mentions it.
- **Dota is a busy feed with only one guide.** It had 25 active posts on 9 October (SUBREDDITS.md), the third-busiest after Valorant and Marvel Rivals, and its only guide is the Battle Cup. 79% of Dota player posts and 78% of group posts tick "Ranked".
- **Dota is where the site's Reddit posts did best** (SUBREDDITS.md), so a guide a Dota player would link has a known audience.
- **Search Console.** No Dota ranked or party query reaches the site yet. The feed draws LFG and finder queries ("dota 2 party finder", "dota 2 mmr lfg"), and the Battle Cup guide its own; Dota ranked queries are what the site doesn't answer.

**Why not Dota's pro scene or team MMR.** Valve's own circuit ended with the DPC, and team MMR for a five under a team identity looks like legacy client text (a player's report in Valve's tracker, March 2026, says the official-team option in a five-stack's queue shows nothing in the game). The guide mentions neither.

## Template

**Recommended**: `how-to-guide`, as the other ranked guides. The reader has just been refused, or seen the warning, or wants to know before they invite a friend. What sets the guide apart:

- the client's messages quoted word for word, and what each one means, in one table
- the honest answer on the number: Valve published 2,800 MMR in 2019, cut it to 2,000 for a day, and hasn't given a number since; players still report 2,800
- the Immortal rules: Divine and Immortal only (2019, still reported), and no party above 8,500 (2025)
- how a party queues for Ranked Roles now that Ranked Classic is gone: both high-demand roles between them, a token each, or every role selected
- the abandon rule that costs the whole party a loss

## Target keywords

- **Primary:** dota 2 party mmr difference, dota 2 party mmr max difference, dota 2 ranked with friends, dota 2 party mmr too far apart
- **Secondary:**
  - dota 2 party mmr gap, party mmr range, mmr party limit, ranked party limit, ranked party difference
  - dota 2 rank difference party, max rank difference, ranked max mmr difference, rank difference queue, max mmr difference party
  - dota 2 mmr difference party 2025
  - dota 2 ranked party size, ranked party of 4, 5 stack
  - dota 2 immortal party, immortal party queue, immortal rank party, immortal draft party
  - dota 2 solo vs party mmr, solo and party mmr
  - dota 2 ranked requirements, ranked 100 hours, unlock ranked 100 hours, how many hours to play ranked, can t play ranked after 100 hours
  - dota 2 ranked classic removed, ranked classic vs roles, role queue tokens, how to get role queue tokens
  - dota 2 5 stack surrender, 5 stack gg
- **Leave to the feed:** "dota 2 party finder", "party finder discord", "dota 2 party discord"
- **Leave out:** rank distribution, medal MMR tables beyond what the gap needs, Immortal Draft's drafting rules, the 9,500 cap beyond a line, buying or unlocking accounts ("how to play ranked dota 2 without 100 hours" gets the honest answer: you can't, and the FAQ says so)

## Search intent

Mostly a player whose party has just been refused, or who saw the yellow warning and wants to know if it matters: can we queue together, and if not, why? Second, a new player whose friend wants to bring them into Ranked: what do they need first? Third, an Immortal who can't queue with friends below Divine, or anyone above 8,500 who can't queue with anyone. The guide answers each in its first lines and in the FAQ, then sends the reader to find a party within range.

## Recommended title

- **heading (H1):** Dota 2 team size, party size and playing ranked with friends
- **title:** Dota 2 ranked with friends: party MMR gap, party size and Immortal parties
- **slug:** `dota-2-ranked-with-friends`. It matches the sibling ranked guides and still fits if Valve moves the gap or the 8,500 line.

## Meta description

Dota 2 ranked takes parties of one to five, as long as their MMRs aren't too far apart. What Valve has said about the gap, who can't party with whom, and what each player needs first.

(The final text gets checked for length against the siblings in `Guides.purs`.)

## TL;DR draft (In short)

- Ranked takes parties of one to five. Every player needs the unranked hours that unlock Ranked, a phone number linked to their Dota account, and must be out of low priority with a behaviour score that allows Ranked.
- A party whose MMRs are too far apart is refused with "Party members' MMRs are too far apart". The last limit Valve published, in 2019, is 2,800 MMR from the highest to the lowest player, and players still report 2,800.
- A party inside the limit but far apart gets a warning instead: it can queue, but Valve says it gets worse matches and longer queues.
- An Immortal can party in Ranked only with Divine and Immortal players, a 2019 rule players still report. Above 8,500 MMR, nobody can queue Ranked as a party, since March 2025. Unranked has neither rule.
- Ranked is Ranked Roles since July 2026. A party plays it free if it queues both high-demand roles between them; otherwise each player spends a Role Queue Token, or selects every role. A full five always can.
- If one player abandons a ranked match before first blood, the whole party takes the loss.

## Information gain

- **The number's history, from Valve's own posts.** 2,800 MMR was the limit until 10 October 2019, when Valve cut it to 2,000 ("We'll consider further reductions to this spread over time, as the current value is still quite large"). It reverted the cut on 11 October and added the warning instead: "we've added a UI indicator when large MMR spreads exist in parties to let players know that being in such parties will negatively impact match quality and queue times." The warning's text first appears in the client build of 17 October 2019. So the 2,000 that older pages repeat is the cut that lasted a day, the warning players see is Valve's replacement for it, and the 2,500 the AI Overview now gives traces back to an unsourced wiki line. Valve hasn't restated 2,800; players' reports from 2021 to 2025 all fit it. The guide says both.
- **Why medals don't settle it.** Valve: "we always match based on MMR and not medals" (October 2019). A medal shows a range of MMR, so two friends a set number of medals apart may or may not be refused. The guide says to compare MMR, which the client shows each player, not medals.
- **The top of the ladder.** Valve, 18 October 2019: "Immortal players can now only party with Immortal or Divine players in Ranked." Valve, 10 October 2019: in a party with an Immortal, "every player in that party will be considered the same rank as the highest player in that party". Neither has been restated or withdrawn; players report the first in 2025, and Fandom states both. Valve, 19 March 2025: "Players above 8500 MMR who are guaranteed to play an Immortal Draft game may not queue for ranked as a party. Unranked is unchanged." The client's "too high to play ranked modes as a party" message came in that week's build. Since 30 July 2026, "All players are now between 1 and 9500 MMR" and "The cutoff for Immortal Draft is still 8500."
- **Ranked Roles for a party, now the only standard ranked mode.** The Summer Scrub (30 July 2026): "Random Draft and Ranked Classic have been removed from the available Ranked modes", a new option "Automatically select all roles when no Role Queue Tokens available", and 5 tokens when a player first unlocks Ranked. The client: "Your party needs to queue for both high-demand roles", or each player "will spend a Role Queue Token"; "Some players in your party are out of Role Queue Tokens. Select all roles to be eligible for Role Queue."; "Your party has all 5 roles. Each player will earn Role Queue Tokens."; "Full parties are always eligible for Ranked Roles, but do not earn more Tokens for future use." Valve's notes of 1 July 2026 loosened only the solo rule (one high-demand role); the party strings still say both, and Valve's notes say nothing new for parties.
- **One player's problem is the party's.** The client turns the whole party away for one member's low priority ("One or more party members are in the low priority matchmaking pool"), low behaviour score ("A member of your party has a low Behavior Score, preventing you from queueing for Ranked Games", in the client since August 2023), missing hours or missing phone number. And "When a player abandons a ranked game before first blood, their entire party receives a loss". Two players' reports in Valve's tracker (August and September 2026) have a party losing 25–30 MMR each after one member dropped during hero selection.
- **Fives.** Since 6 July 2022 a full party can be matched against "any valid opposing team", not only another five, and can surrender after 30 minutes if all five chat "gg": "This is scored as a loss." (Valve).
- **Party MMR is one number now.** Valve gave solo games 30 MMR and party games 20 from 16 January 2020, on one MMR, and in May 2023 moved gains towards ±25 "for players with high rank confidence", by the teams' ratings. The client's "Party MMR" labels are from the years of separate solo and party MMR. Players report bigger gains at lower ranks in 2026, but no Valve note says so, so the guide answers "solo vs party mmr" only with what Valve said: one MMR, and since 2023 gains set by the teams' ratings.

## Content outline

### Introduction (~110 words)

Lead with the answer: Dota's Ranked takes parties of one to five, but refuses a party whose MMRs are too far apart. Valve's last published limit is 2,800 MMR, from 2019, not the 2,000 or 2,500 other pages give, and players still report 2,800. An Immortal parties only with Divine and Immortal players, and above 8,500 MMR nobody can party at all. Then "This guide is for …", "It covers …", and the link to every game's team format.

### In short

As above.

### H2: Party size and who can play Ranked

Cover image. Dota is five against five, and Ranked takes parties of one to five ("You must have between 1 and 5 non-coach players to find a match"; coaches aren't allowed in Ranked). The client's "Parties of four are currently not allowed" string survives in the localisation file, but the client no longer references it, so fours can queue. What every player in the party needs before the party can queue, each with the client's message:

- the unranked hours: "all party members must have played at least {d:required_play_time} hours of unranked matchmade games". The client's number is a parameter; [Liquipedia](https://liquipedia.net/dota2/Weekend_Battle_Cup) and Fandom give 100, so the guide says "100 by Liquipedia's count", as the Battle Cup guide does.
- a phone number: "Ranked Matchmaking requires a unique phone number associated to your Dota account" (client), since April 2017 (Valve). One number serves one Dota account at a time, with a cooldown before it moves.
- no low priority, and a behaviour score high enough for Ranked. Valve publishes no threshold for Ranked; the client says only that a low score blocks it.

A friend who's new to Dota plays unranked with the party until they unlock Ranked, and gets 5 Role Queue Tokens when they do.

### H2: How far apart a party's MMR can be

The messages, quoted: the refusal ("Party members' MMRs are too far apart to participate in ranked matchmaking.") and the warning ("Your party has a larger than recommended difference in ranks between party members. This will result in the matchmaker providing you lower quality matches."). The guide's one table holds these and the other messages a party can see (below).

The number, honestly: 2,800 MMR from highest to lowest until October 2019; cut to 2,000 on 10 October and reverted on 11 October, with the warning added; no number from Valve since. Then, as players' reports: a party 2,820 apart refused and 2,800 apart allowed, and reports through 2025 that fit 2,800. Never as Valve's rule. The pages that give 2,000, 2,500 or one medal aren't named; the guide says pages give smaller numbers, where 2,000 came from, and that Valve has never published 2,500.

Why medals mislead (Valve's "MMR and not medals"), and to compare the numbers on each player's profile. Third-party tables put a star at about 150–160 MMR, so 2,800 is roughly three and a half medals; hedge it as an estimate, or leave it out.

Unranked has no such limit: Valve's 2019 post says the spread limit "only applies to ranked matchmaking".

### H2: Immortal and high-MMR parties

From October 2019: an Immortal can party in Ranked only with Divine and Immortal players, and Immortals are matched only with Divine and Immortal players. Given as Valve's 2019 rule that players still report (an Immortal refused with a Divine 1 friend in 2025), so an Immortal with an Ancient friend plays unranked. The October 2019 rule that a party with an Immortal counts at its highest player's rank goes in one hedged sentence, as 2019's, or is left out.

From 19 March 2025: above 8,500 MMR, "roughly the top 0.5% of players", every ranked game is Immortal Draft and the player can't queue Ranked as a party; they also need an official name. From 6,500 MMR a player plays Immortal Draft only when matched with someone above 8,500. The client's "Party members' MMR is too high to play ranked modes as a party." is this rule. Since July 2026 MMR runs from 1 to 9,500, and 8,500 is still the cutoff. The client's "For high MMR Immortals, Role Queue may be disabled." in one line, or left out.

### H2: How a party is matched and what it plays for

- Ranked Roles: since July 2026 the only standard ranked mode, with Ranked Classic and Random Draft removed. Each player picks the roles they'll play. A party needs both high-demand roles between them, or each player spends a Role Queue Token; a player out of tokens selects every role (the Ranked Play tab can do this automatically); a party that covers all five roles earns tokens; a full five always plays Ranked Roles and earns none.
- Matching: by MMR, not medals. Valve's 2017 Solo Queue option, "Strict Solo Ranked Matchmaking" in the client ("Do not match with or against parties when playing ranked games"), lets any solo player opt out of meeting parties; it isn't a Dota Plus feature. One line, hedged until the settings screen is checked.
- Fives can meet any valid team since July 2022 and can surrender together after 30 minutes, scored as a loss.
- One MMR for solo and party games. Valve's 2020 split (30 solo, 20 party) and its 2023 change, given as dated facts or left out if they can't be put plainly.
- A party that's inside the limit but far apart gets the warning: worse matches and longer queues, by Valve's own words.

### H2: When one player leaves

The client: an abandon before first blood gives "their entire party" a loss, though no other stats are recorded; abandons lead to low priority, and a party with a member in low priority can't queue Ranked. Players report a whole party losing MMR after one member dropped in hero selection. So a party is only as reliable as its least reliable member: queue with people who'll stay.

### H2: Where a party too far apart can play

Two or three sentences: unranked (All Pick, no spread limit and no Immortal rule, by Valve's posts), Turbo (unranked), and the Battle Cup, which takes a five of any ranks at its highest player's tier, linked to [How the Dota 2 Battle Cup works, and how to find a team for it](/guides/dota-2-battle-cup).

### H2: Finding a party in range

Recruit within the limit with room to spare, since MMR moves every match; an Immortal recruits Divines and Immortals; near 8,500, play solo or recruit for unranked and the Battle Cup. Roles: the seed's five positions, Carry (1) to Hard support (5); a party that covers both high-demand roles plays Ranked Roles without tokens, so say which you play (the client names no high-demand role permanently, so the guide doesn't name them). **Post on TeamTavern:** pick your "Rank" (medal and star, "Legend 3"), your "Position", your "Server", and "Ranked" under "Looking for", and add Steam and Discord as contacts. A group post gives a rank range, so keep it narrow enough to queue together: three in ten ranked group posts on TeamTavern ask for a range wider than one party can queue (see Adding TeamTavern's data). Feed link: `[Dota 2 players and groups on TeamTavern](/games/dota-2)`.

### FAQ (6)

- **What is the max MMR difference for a party in Dota 2?** Valve's last published limit is 2,800 MMR, from October 2019, and players still report 2,800. Valve cut it to 2,000 for a day that month and hasn't given a number since. A smaller gap can still bring the warning, and an Immortal can't party below Divine.
- **Can Immortal players party in Dota 2 ranked?** With Divine and Immortal players, below 8,500 MMR. Above 8,500, not at all since March 2025. Both can party in unranked.
- **Can you play Dota 2 ranked as a party of four?** Yes; Ranked takes one to five.
- **Why can't I play ranked with my friend in Dota 2?** Too far apart, an Immortal with someone below Divine, one of you above 8,500, missing hours, a phone number, low priority or a low behaviour score: the table.
- **How many hours do you need to play ranked in Dota 2?** 100 hours of unranked matchmade games, by Liquipedia's count; the client checks it for every party member.
- **Was Ranked Classic removed from Dota 2?** Yes, on 30 July 2026, with Random Draft. A party plays Ranked Roles: both high-demand roles between you, a token each, or every role selected. (Replaces the old "less MMR in a party" question, which Valve's notes no longer answer plainly.)

### Conclusion: Find your party (~90 words)

Three or four bullets: compare MMR, not medals, and stay well inside the gap; Immortals party with Divines and Immortals, and above 8,500, play solo; every player unlocks Ranked first, with a phone number and a clean record; one player's abandon costs everyone. Then the call to post and the feed link. Valve runs no official Dota 2 Discord (checked 2026-12-02), so the section names none.

## The guide's one table

The client's messages a party can see, and what each means:

| Message | What it means |
|---|---|
| Party members' MMRs are too far apart to participate in ranked matchmaking. | The spread is past the limit, or an Immortal is partied below Divine |
| Your party has a larger than recommended difference in ranks … | Within the limit, but worse matches and longer queues |
| Party members' MMR is too high to play ranked modes as a party. | Someone is above 8,500 MMR |
| … all party members must have played at least … hours of unranked matchmade games. | Someone hasn't unlocked Ranked |
| One or more party members are in the low priority matchmaking pool. | Someone has low priority games to play |
| A member of your party has a low Behavior Score … | Someone's behaviour score is too low for Ranked |
| All party members must have an associated phone number … | Someone has no phone number linked |
| Some players in your party are out of Role Queue Tokens. … | Select every role, or cover both high-demand roles |

Which message an Immortal with a Legend friend sees is inferred: the client has no message of its own for the Immortal rule, so the first row's is the likeliest. The phone message is the client's general one ("in order to play that game mode"), which names the members without a number; the client also has a per-player "Ranked Matchmaking requires a unique phone number".

## Facts, with sources

Client strings are from `dota_english.txt` on GameTracking-Dota2's `master`, build 6995 (24 November 2026), unchanged for every string below since the build of 3 November. "In use" means the client binary's string list references the key. Valve's announcements link to `steamcommunity.com/games/dota2/announcements/detail/<id>`, and the 2019–2020 update notes to `store.steampowered.com/oldnews/<n>`, which render without script; the store's `news/app/570/view/<gid>` pages never finished loading in Edge. Each link was opened on 2026-12-02 and its title and quotes found there.

| Fact | Source | Date |
|---|---|---|
| "Party members' MMRs are too far apart to participate in ranked matchmaking." | client, `CompetitiveMMSpreadTooLarge`, in use | in GameTracking's oldest copy (July 2018) |
| "Your party has a larger than recommended difference in ranks between party members. This will result in the matchmaker providing you lower quality matches." | client, `CompetitiveMMLargeRankSpreadWarning` | first in build 3814, 17 Oct 2019 |
| "Party members' MMR is too high to play ranked modes as a party." | client, `CompetitiveMMRankPreventsParties`, in use | first in client 6364 (d2vpkr), 20 Mar 2025 |
| "all party members must have played at least {d:required_play_time} hours of unranked matchmade games"; "One or more party members does not have enough unranked play time to unlock ranked matchmaking." | client, `CompetitiveMMNotUnlocked_Party`, `CompetitiveMMNotEnoughPlayTimePartyMember`, both in use | current |
| "Your party is not allowed in ranked matchmaking. One or more party members are in the low priority matchmaking pool." | client, `CompetitiveMMNoLowPriority_Party`, in use | current |
| "A member of your party has a low Behavior Score, preventing you from queueing for Ranked Games."; Behavior Score "dictates availability of features such as … ranked play" | client, `DOTA_MatchmakingRestrictedFromRanked_Description` (in use), `DOTA_PlayerBehaviorSummary_Popup_BehaviorScoreInfo` | first in client 5813 (d2vpkr), 30 Aug 2023 |
| "Ranked Matchmaking requires a unique phone number associated to your Dota account."; "All party members must have an associated phone number in order to play that game mode."; a number in use on another account can't move until "a cooldown has passed" | client, `ranked_phone_status_steam_label`, `MMMemberMissingAnchoredPhoneNumber1`, `ranked_phone_anchor_result_error_already_in_use` | current |
| "When a player abandons a ranked game before first blood, their entire party receives a loss, even though stats are not otherwise recorded." | client, `DOTA_Chat_AbandonedRankedBeforeFirstBloodParty` | July 2018 or earlier |
| "abandoning games in all other game modes may lead to punishment by placement in the low-priority queue" | client, `DOTA_Chat_AbandonLimitedHeroExplanation` | current |
| "You must have between 1 and 5 non-coach players to find a match."; "Coaches are not permitted in ranked matchmaking" | client, `PartyNotValidToMM`, `CompetitiveMMNoCoaches` (in use) | current |
| "Your party needs to queue for both high-demand roles."; "Each party member will spend a Role Queue Token and receive their selected roles."; "Some players in your party are out of Role Queue Tokens. Select all roles to be eligible for Role Queue."; "Your party has all 5 roles. Each player will earn Role Queue Tokens."; "Full parties are always eligible for Ranked Roles, but do not earn more Tokens for future use."; "For high MMR Immortals, Role Queue may be disabled." | client, `DOTA_Play_RR_PartyMissingQP`, `DOTA_RR_PartySpendingQP`, `DOTA_Play_RR_PartyQPEmpty`, `DOTA_Play_RR_PartyGainingQP`, `DOTA_RR_FiveStack` (in use), `DOTA_RR_Reason` | first in build 3934, 16 Jan 2020 (Ranked Roles) |
| "Automatically select all roles when no Role Queue Tokens available" | client, `DOTA_settings_ranked_role_queue_automatically_select_all` | first in client 6874 (d2vpkr), 31 Jul 2026 |
| "Strict Solo Ranked Matchmaking": "Do not match with or against parties when playing ranked games." | client, `dota_settings_match_solo_queue`, beside the same option for fast queue, a mode removed in 2020 | July 2018 or earlier |
| "Parties of four are currently not allowed in ranked matchmaking."; "MMR is too high to participate in ranked matchmaking in the Reborn beta" | client, `CompetitiveMMNo4Stacks`, `CompetitiveMMRTooHighS2`: in the localisation file since July 2018 or earlier, not referenced by the client binary; not used | — |
| Phone required for Ranked: "players must register a unique phone number to their account in order to queue for Ranked matches"; Solo Queue: "solo players who enter Ranked Matchmaking can now choose to be matched only with other solo players" | [Matchmaking Update](https://steamcommunity.com/games/dota2/announcements/detail/1288436421442600920) | 2017-04-20 |
| "we're reducing the acceptable MMR spread within a party from 2800 to 2000 … This limitation only applies to ranked matchmaking."; Immortal parties: "every player in that party will be considered the same rank as the highest player in that party"; "we always match based on MMR and not medals" | [Continuing Matchmaking Updates](https://steamcommunity.com/games/dota2/announcements/detail/3705825339992972680) | 2019-10-10 |
| "On Friday we reverted the change that reduced the hard limit for MMR party spread in ranked matchmaking … we've added a UI indicator when large MMR spreads exist in parties" | [Dota 2 Update – October 16th, 2019](https://store.steampowered.com/oldnews/55162) | posted 2019-10-17 |
| "Immortal players can now only party with Immortal or Divine players in Ranked."; "Immortal players will only ever be matched with other Immortal or Divine players in Ranked." | [Dota 2 Update – October 18th, 2019](https://store.steampowered.com/oldnews/55280) | 2019-10-18 |
| parties of two and three can meet a five "when the need is high"; "Added the Strict Solo Matchmaking option back for fast queue games"; "makeups like 2-2-1 will valid" | [November 11th, 2019](https://store.steampowered.com/oldnews/55991), [December 17th 2019](https://store.steampowered.com/oldnews/57029) | 2019 |
| "solo games will now give 30 MMR and party games will now give 20 MMR"; Ranked Roles and Ranked Classic replace Fast and Slow queue | [Dota 2 Update – January 16th, 2020](https://store.steampowered.com/oldnews/57689) | 2020-01-16 |
| "Full parties are now permitted to match against any valid opposing team"; full parties may all chat "gg" to surrender after 30 minutes; "This is scored as a loss." | [Dota 2 Update – 7/6/2022](https://steamcommunity.com/games/dota2/announcements/detail/3345626689219703193) | 2022-07-06 |
| Immortal Draft from 6,500 MMR; MMR gains by the teams' ratings, "closer to +/-25 MMR" for high rank confidence | [7.33c Gameplay Patch](https://steamcommunity.com/games/dota2/announcements/detail/6247100012256123105) | 2023-05-14 |
| Above 8,500 MMR ("roughly the top 0.5% of players"): all ranked games Immortal Draft, an official name required, "may not queue for ranked as a party. Unranked is unchanged."; 6,500+ plays Immortal Draft only with a player above 8,500 | [Dota 2 Update – 3/19/2025](https://steamcommunity.com/games/dota2/announcements/detail/537722458840499890) | 2025-03-19 |
| "solo players need to select at least one of the high-demand roles in order to not spend a Role Queue Game" | [Dota 2 Update – 7/1/2026](https://steamcommunity.com/games/dota2/announcements/detail/670621050832160175) | 2026-07-01 |
| "All players are now between 1 and 9500 MMR."; "The cutoff for Immortal Draft is still 8500."; "Random Draft and Ranked Classic have been removed from the available Ranked modes."; the auto-select option, "defaulted false"; "When players unlock Ranked for the first time, they also get 5 role queue tokens." | [Summer Scrub 2026](https://www.dota2.com/summerscrub2026), Matchmaking section, linked from Valve's [7.41e post](https://steamcommunity.com/games/dota2/announcements/detail/1839676055886687) | 2026-07-30 |
| Ranked needs "at least 100 hours in unranked matchmaking" | [Liquipedia](https://liquipedia.net/dota2/Weekend_Battle_Cup) (Fandom's Matchmaking page dates it to 17 September 2019; no Valve post found) | edited 2026-08-07 |

No Valve post, patch page or gameplay datafeed entry from 20 March 2025 to 2 December 2026 changes parties or the spread; the July 2026 role note and the Summer Scrub's matchmaking section are the only ranked changes. 7.42 (18 November 2026) and 7.42a (24 November) carry none.

What the ranking pages say (named here, not in the guide):

- Google's AI Overview, 2026-12-02: "around 2,500 MMR (historically cited around 2,800 MMR before tightening)", "roughly 2,500 MMR in 2026 updates", "typically around 2,500 to 2,800"; Immortals "cannot queue ranked with much lower ranks (such as Ancient or below)", which is right.
- teamsmurf, "Can Players With a Huge MMR Gap Queue Together?" ("Updated July 2026", Google dates it 11 August 2026): "approximately 2,500 MMR", "consistently cited by the Dota 2 wiki", and "Some players report being blocked at gaps closer to 2,000 MMR".
- teamsmurf, "How Party MMR Is Calculated When Ranks Don't Match" ("Updated August 2026"): a "+-1 medal" rule, "within one medal tier", for every party below the top 1,000 Immortals. Wrong by players' reports.
- Fandom's Matchmaking page: "2500 or more apart", unsourced, beside the 2019 Immortal rules and "100 hours of playtime".
- 2,000 MMR: older guides and Steam discussions. It is the cut of 10 October 2019 that Valve reverted on 11 October.
- Dot Esports (updated 26 July 2024), SteelSeries (21 October 2025), Esports Insider (3 September 2026) and Sportskeeda (2021) give no party limit. Liquipedia's Matchmaking Rating page (edited 17 September 2024) gives the 2020 30 and 20 MMR.

Players' reports (read, never linked):

- 2,820 apart refused, 2,800 allowed (Reddit, December 2021)
- 2,800 "unless you're immortal which locks you only being able to play with divine 1 or above" (Reddit, February 2025)
- an Immortal at 5,600 refused with a Divine 1 friend at 4,600, and the same player, at Divine 5, queuing with an Archon 4 "on the maximum limit" a month earlier (Reddit, March 2025)
- refused with a friend about 2,800 below, allowed with one 1,900 below; a 2,000 friend allowed with a 4,300 one (Reddit, September 2025)
- a player at about 4,600 still queues with a Crusader friend (Reddit, September 2025), which doesn't fit 2,800 by medal tables; treated as an outlier
- solo players with low behaviour scores switch off the option to meet parties, so it exists for solo players (Valve's tracker, September 2025)
- a five each lost 30 MMR when one member's Steam crashed in hero selection (Valve's tracker, 6 September 2026); a duo lost 25–30 MMR when one member dropped in picking (13 August 2026)
- the official-team option in a five-stack's queue shows nothing in the game (Valve's tracker, 14 March 2026)
- gains of up to 40 MMR at low ranks in 2026 (Reddit, October and November 2026), with no Valve note behind them; left out

## Unconfirmed, kept out or hedged

- **The current spread limit.** Valve's last number is 2,800 (October 2019); players' reports fit it through 2025. Valve hasn't restated it. The guide gives Valve's number as Valve's and the reports as reports.
- **Where the warning starts.** Valve gives no number. Left out.
- **The 2019 Immortal rules.** Immortal or Divine only: Valve's 2019 rule, reported by players in 2025, stated as both. A party with an Immortal counting at its highest player's rank: hedged as 2019's, or left out.
- **Which message the Immortal rule shows.** No message of its own in the client; the spread message inferred.
- **The unranked hours.** Liquipedia's and Fandom's 100; the client's number is a parameter, and no Valve post gives it.
- **How a party out of tokens queues.** From the client's strings and the Summer Scrub; inferred that selecting every role is the only way left once Ranked Classic is gone. The client's "Queue Ranked Classic" strings remain, unused by the mode list.
- **MMR per game for a party.** 20 by the 2020 note; changed by 7.33c in 2023; players report 30 for a five and bigger gains at low ranks in 2026. Left out beyond Valve's dated notes.
- **The behaviour score threshold for Ranked.** Not published. Left out.
- **Medal-to-MMR conversion.** Third-party estimates only. Hedged or left out.
- **Strict Solo Ranked Matchmaking.** Valve's 2017 option for every solo player, not Dota Plus; players report it in 2025. Whether the settings screen still shows it today is for the client check. One hedged line or left out.

## Still to check in the game

Everything else was checked on 2026-12-02. These need the client, ideally with a friend at a known MMR:

- **The refusal.** A party about 2,700 apart queues and one about 2,900 apart is refused with "too far apart"; where the warning starts, if one can be seen.
- **An Immortal with a friend below Divine.** Which message shows.
- **Ranked Roles for a party out of tokens.** That "Some players in your party are out of Role Queue Tokens" shows, that selecting every role lets it queue, and that no Ranked Classic button remains. Which roles are high-demand on the day, only to describe the screen, not to name in the guide.
- **A party of four** queues Ranked.
- **Strict Solo Ranked Matchmaking** is still in Settings.
- **The phone message** a party sees when one member has no number linked.
- **The unranked hours** the client shows a new account ("hours played"), to confirm 100.

## Adding TeamTavern's data

From the production backup of 5 November 2026 (restored as `scratch_20261105`):

- **Posts that tick "Ranked":** 2,588 of 3,257 Dota player posts (79%) and 209 of 268 group posts (78%), all time. Of posts updated in the 30 days to 5 November, 50 of 62 player and 3 of 5 group posts.
- **Group rank ranges:** 199 ranked group posts give one. 107 span two medals or less; 42 span more than 18 stars, roughly 2,800 MMR by third-party medal tables, so their ends couldn't queue together; and 32 run from Immortal to below Divine 1, which the Immortal rule refuses (15 posts are both). Together, 59 of 199, three in ten ranked group posts, ask for a range one party can't queue. Worth a sentence in the recruiting section, hedged on the medal tables.
- **Immortal share:** 240 of 2,383 ranked player posts that give a rank are Immortal (10%), so the Immortal section speaks to a real share of the site's players. The seed's one "Immortal" option can't show who is above 8,500; leave that out.

Imported posts keep their old ranks, so counts are of what players posted, 2019–2026.

## Internal links

- Opening paragraph: every game's team format, `/guides/join-an-esports-team#your-games-team-format`
- "Where a party too far apart can play": [How the Dota 2 Battle Cup works, and how to find a team for it](/guides/dota-2-battle-cup)
- **Join guide:** the Dota 2 H3 gains the ranked sentence the siblings have, before the Battle Cup link: "Most fives start in ranked, which takes parties of one to five as long as their MMRs aren't too far apart. [Dota 2 team size, party size and playing ranked with friends](/guides/dota-2-ranked-with-friends) covers who can queue together and how to find a party in range." Its `updated` moves.
- **Battle Cup guide:** its "Calibrated for Ranked" bullet can link here for what unlocking Ranked takes. Optional; if it changes, its `updated` doesn't move, since no fact changes.
- **Make guide:** no change. It doesn't link the ranked guides, and its Dota row is the Battle Cup's.

## Trust signals and schema

Organisation as author, Article JSON-LD as the siblings have, `games` naming `dota-2` so the cover shows in the list and on shared links.

## Keeping it current

Recheck when:

- Valve's notes or dota2.com update pages mention parties, MMR spread, Immortal Draft or Ranked Roles again (the news API as above, and the Matchmaking section of each big update's dota2.com page, which the Steam post only links)
- the client's `CompetitiveMM*`, `DOTA_RR_*` or `DOTA_Play_RR_*` strings change (grep GameTracking-Dota2)
- a new ranked season or MMR reset is announced

## Implementation

As the skill sets out: the guide in `Server/Guide/dota-2-ranked-with-friends.md`, registered in `Guides.js` and `Guides.purs`, the join guide's Dota 2 H3, a test in `guides.spec.ts`, and the slug in `crawlers.spec.ts`, `accessibility.spec.ts`, `phone.spec.ts` and `screenshots.mjs`. The guide's one table is the client's party messages and what each means.
