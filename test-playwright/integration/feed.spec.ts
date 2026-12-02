import { expect, Page, test } from "@playwright/test";
import { signIn } from "../accounts";
import { expectPage } from "../pages";
import { reportZone } from "../zones";

// Valorant's seeded posts (`stacks/test-seed/players.sql`): ValorantTester's player post
// (Platinum 1, Duelist, Casual), GroupTester's group Night Owls (Platinum 1 to Diamond 3,
// Ranked) and community Radiant Rising (Casual and Ranked), and ExpiredTester's player post,
// past its 30 days. Fewer than a batch, so the feed never offers Load more.
const feedPath = "/games/valorant";
const olderPosts = /^Older posts/;

// The feed from the top: tier headings, the divider and each card's name, in order.
const feedOrder = (page: Page) => page.locator(".feed").locator(".tier-heading, .divider, .card-name");

// The feed is busy from the moment it asks for posts until the latest request answers.
const expectSettled = (page: Page) => expect(page.locator(".feed")).toHaveAttribute("aria-busy", "false");

const card = (page: Page, name: string) =>
    page.locator(".card").filter({ has: page.getByRole("link", { name, exact: true }) });

// A chip opens its field's editor; Escape closes it and the feed follows the change.
async function describe(page: Page, chip: string, fill: (editor: ReturnType<Page["getByRole"]>) => Promise<unknown>) {
    await page.getByRole("button", { name: chip, exact: true }).click();
    const editor = page.getByRole("dialog", { name: chip });
    await fill(editor);
    await page.keyboard.press("Escape");
    await expect(editor).toHaveCount(0);
    await expectSettled(page);
}

// A player who doesn't say they use a microphone misses the groups and communities that
// want one, so the description says so. Valorant's player chips all fit in two rows, so
// none waits behind More.
async function describeMicrophone(page: Page) {
    await page.getByRole("button", { name: "Microphone", exact: true }).click();
    await expectSettled(page);
}

async function describeRankedPlatinum(page: Page) {
    await describe(page, "Looking for", editor => editor.getByLabel("Ranked").check());
    await describe(page, "Rank", editor => editor.getByRole("combobox").selectOption("platinum-2"));
    await describeMicrophone(page);
}

test.describe("the feed", () => {
    test("shows every post by activity while nothing is described, the expired one under the divider", async ({ page }) => {
        await page.goto(feedPath);

        await expect(page.getByRole("heading", { name: "Valorant", level: 1 })).toBeVisible();
        await expect(page.getByText("3 active posts")).toBeVisible();
        await expect(feedOrder(page)).toHaveText(
            ["Radiant Rising", "Night Owls", "ValorantTester", olderPosts, "ExpiredTester"]);
        await expect(page.getByRole("link", { name: "Publish post" })).toHaveCount(0);
        await expect(page.getByRole("button", { name: "Load more" })).toHaveCount(0);
    });

    test("puts the posts that fit the description first and marks what fits", async ({ page }) => {
        await page.goto(feedPath);
        await describeRankedPlatinum(page);

        await expect(feedOrder(page)).toHaveText([
            /^Fits you\s*2$/, "Radiant Rising", "Night Owls",
            /^Missing one thing\s*1$/, "ValorantTester",
            olderPosts, "ExpiredTester",
        ]);
        await expect(card(page, "Night Owls").locator(".fact-fit"))
            .toHaveText(["Fits:Platinum 1 – Diamond 3", "Fits:Ranked", "Fits:Microphone required"]);
        await expect(card(page, "ValorantTester").locator(".fact-miss")).toHaveText(["Doesn't fit:Casual"]);
        await expect(card(page, "ValorantTester").locator(".fact-fit")).toHaveText(["Fits:Platinum 1", "Fits:In-game leader"]);
        await expect(page.getByRole("link", { name: "Publish post" })).toHaveAttribute("href", "/games/valorant/post/player?from=feed");
        await expect(page.getByRole("button", { name: "Load more" })).toHaveCount(0);

        // The description is kept for the game, so it outlasts the page.
        await page.reload();
        await expect(page.getByRole("button", { name: "Looking for: Ranked" })).toBeVisible();
        await expect(feedOrder(page)).toHaveText([
            /^Fits you\s*2$/, "Radiant Rising", "Night Owls",
            /^Missing one thing\s*1$/, "ValorantTester",
            olderPosts, "ExpiredTester",
        ]);
    });

    // In a 720 px window, two rows hold all of Valorant's player chips but not all of its
    // group chips.
    test("shows every chip where they fit in two rows, and keeps those that don't behind More", async ({ page }) => {
        await page.setViewportSize({ width: 720, height: 720 });
        await page.goto(feedPath);
        await expect(page.getByRole("button", { name: "Microphone", exact: true })).toBeVisible();
        await expect(page.getByRole("button", { name: "More", exact: true })).toHaveCount(0);

        // Usually online fits beside the group's chips once they are measured, which is
        // when what stays behind More is settled.
        await page.getByLabel("We're a group looking for players").check();
        await expect(page.getByRole("button", { name: "Usually online", exact: true })).toBeVisible();
        await expect(page.getByRole("button", { name: "Microphone", exact: true })).toHaveCount(0);
        await page.getByRole("button", { name: "More", exact: true }).click();
        await expect(page.getByRole("button", { name: "Microphone", exact: true })).toBeVisible();
    });

    // Counter-Strike 2's player chips don't all fit, and Microphone is one that waits behind
    // More, so after a reload it shows only for being on.
    test("keeps a chip shown for holding something, and the focus on it, once it is emptied", async ({ page }) => {
        await page.goto("/games/counter-strike-2");
        await expect(page.getByRole("button", { name: "Wingman rank", exact: true })).toBeVisible();
        await page.getByRole("button", { name: "More", exact: true }).click();
        await page.getByRole("button", { name: "Microphone", exact: true }).click();
        await expectSettled(page);

        await page.reload();
        const microphone = page.getByRole("button", { name: "Microphone", exact: true });
        await expect(microphone).toHaveAttribute("aria-pressed", "true");
        await expect(page.getByRole("button", { name: "More", exact: true })).toBeVisible();

        await microphone.click();
        await expect(microphone).toHaveAttribute("aria-pressed", "false");
        await expect(microphone).toBeFocused();
    });

    test("keeps a field's editor open while its options are picked by their names", async ({ page }) => {
        await page.goto(feedPath);
        await page.getByRole("button", { name: "Looking for", exact: true }).click();
        const editor = page.getByRole("dialog", { name: "Looking for" });
        await editor.getByText("Casual", { exact: true }).click();
        await editor.getByText("Ranked", { exact: true }).click();

        await expect(editor.getByLabel("Casual")).toBeChecked();
        await expect(editor.getByLabel("Ranked")).toBeChecked();
    });

    // ValorantTester can lead; ExpiredTester can't, and Night Owls don't ask for a leader.
    test("fits two players when either can lead, and a group that doesn't ask for a leader either way", async ({ page }) => {
        await page.goto(feedPath);
        await describeMicrophone(page);
        await page.getByRole("button", { name: "In-game leader", exact: true }).click();
        await expectSettled(page);

        await expect(card(page, "ValorantTester").locator(".fact-fit")).toHaveText(["Fits:In-game leader"]);
        await expect(card(page, "ExpiredTester").locator(".fact-fit")).toHaveText(["Fits:In-game leader: you"]);
        await expect(card(page, "Night Owls").locator(".fact-fit, .fact-miss")).toHaveText(["Fits:Microphone required"]);
        await expect(card(page, "Night Owls")).not.toContainText("leader");
    });

    test("narrows to one type of post with Showing", async ({ page }) => {
        await page.goto(feedPath);
        await page.getByRole("group", { name: "Showing" }).getByRole("button", { name: "Groups" }).click();

        await expect(feedOrder(page)).toHaveText(["Night Owls"]);
    });

    test("offers a card's address to share once its details are open", async ({ page, context }) => {
        await context.grantPermissions(["clipboard-read", "clipboard-write"]);
        await page.goto(feedPath);
        await expectSettled(page);
        const nightOwls = card(page, "Night Owls");
        await expect(nightOwls.getByRole("button", { name: "Share" })).toHaveCount(0);

        await nightOwls.getByRole("button", { name: "Details" }).click();
        await nightOwls.getByRole("button", { name: "Share" }).click();

        await expect(page.getByRole("status")).toHaveText("Link copied.");
        const href = await nightOwls.getByRole("link", { name: "Night Owls", exact: true }).getAttribute("href");
        expect(await page.evaluate(() => navigator.clipboard.readText())).toBe(new URL(href!, page.url()).href);
    });

    test("shows a group only players, with no Showing", async ({ page }) => {
        await page.goto(feedPath);
        await page.getByLabel("We're a group looking for players").check();

        await expect(page.getByText("Fill these in about the players you want.")).toBeVisible();
        await expect(page.getByRole("group", { name: "Showing" })).toHaveCount(0);
        await expect(feedOrder(page)).toHaveText(["ValorantTester", olderPosts, "ExpiredTester"]);
    });

    test("starts from the viewer's own post, which leaves the feed until the description is cleared", async ({ page }) => {
        await signIn(page, "valorant@example.com");
        await page.goto(feedPath);

        await expect(page.getByText("Showing what fits your player post.")).toBeVisible();
        await expect(page.getByRole("button", { name: "Rank: Platinum 1" })).toBeVisible();
        await expect(page.getByRole("link", { name: "Publish post" })).toHaveCount(0);
        await expect(card(page, "ValorantTester")).toHaveCount(0);

        await page.getByRole("button", { name: "Clear all" }).click();
        await expect(card(page, "ValorantTester")).toHaveCount(1);
        await expect(page.getByText("Showing what fits your player post.")).toHaveCount(0);
    });

    test("renews the viewer's expired post, which moves up above the divider", async ({ page }) => {
        // RenewTester's Rainbow Six Siege post is past its 30 days.
        await signIn(page, "renew@example.com");
        await page.goto("/games/rainbow-six-siege");
        await page.getByRole("button", { name: "Clear all" }).click();
        await expectSettled(page);
        await expect(card(page, "RenewTester")).toHaveClass(/card-expired/);

        await card(page, "RenewTester").getByRole("button", { name: "Renew" }).click();

        await expect(page.getByRole("status")).toHaveText("Renewed. Your post stays active for 30 days from today.");
        await expectSettled(page);
        await expect(card(page, "RenewTester")).not.toHaveClass(/card-expired/);
        await expect(card(page, "RenewTester").locator(".card-freshness")).toHaveText("Active just now");
        await expect(page.locator(".feed .divider")).toHaveCount(0);
    });

    test("offers to update the viewer's post once the description differs from it", async ({ page }) => {
        await signIn(page, "group@example.com");
        await page.goto(feedPath);

        await expect(page.getByLabel("We're a group looking for players")).toBeChecked();
        await expect(page.getByText("Showing what fits Night Owls, your group post.")).toBeVisible();
        await expect(page.getByRole("button", { name: "Rank range: Platinum 1 – Diamond 3" })).toBeVisible();

        await page.getByRole("button", { name: "Microphone", exact: true }).click();
        await expect(page.getByText("Update Night Owls with this", { exact: false })).toBeVisible();
        await expect(page.getByRole("link", { name: "Update post" })).toHaveAttribute("href", "/games/valorant/post/group?from=feed");
    });

    test("comes back from a post's page as it was left", async ({ page }) => {
        await page.setViewportSize({ width: 1280, height: 600 });
        await page.goto(feedPath);
        await describeRankedPlatinum(page);
        const details = card(page, "Night Owls").getByRole("button", { name: "Details" });
        await details.click();
        await expect(details).toHaveAttribute("aria-expanded", "true");

        const target = card(page, "ValorantTester");
        await target.scrollIntoViewIfNeeded();
        const y = await page.evaluate(() => window.scrollY);
        expect(y).toBeGreaterThan(0);

        await target.getByRole("link", { name: "ValorantTester" }).click();
        await expectPage(page, /^\/games\/valorant\/posts\/\d+$/);
        await page.goBack();

        await expectPage(page, feedPath);
        await expect(details).toHaveAttribute("aria-expanded", "true");
        await expect.poll(() => page.evaluate(() => window.scrollY)).toBe(y);
        await expect(page.getByRole("button", { name: "Looking for: Ranked" })).toBeVisible();
    });

    test("is not found for a game the site doesn't have", async ({ page }) => {
        await page.goto("/games/nonexistent");

        await expect(page.getByRole("heading", { name: "Page could not be found." })).toBeVisible();
        await expect(page.locator('meta[name="renderready-status-code"]')).toHaveAttribute("content", "404");
    });
});

// Every seeded account was born in 2000. ValorantTester and Night Owls use a microphone,
// ExpiredTester doesn't, and OverwatchTester ranks mid-ladder, Emerald 3, on every role.
test.describe("what fits between players", () => {
    test("holds neither a microphone nor a gap in age between two adults", async ({ page }) => {
        await page.goto(feedPath);
        await describe(page, "Rank", editor => editor.getByRole("combobox").selectOption("platinum-2"));
        await describe(page, "Age", editor => editor.getByLabel("Your age").fill("40"));
        await describeMicrophone(page);

        await expect(card(page, "ValorantTester").locator(".fact-miss")).toHaveCount(0);
        await expect(card(page, "ValorantTester").locator(".facts")).not.toContainText("Age");
        await expect(card(page, "ExpiredTester").locator(".fact-miss")).toHaveText(["Doesn't fit:Gold 1"]);
    });

    test("keeps a player under 18 and an adult apart", async ({ page }) => {
        await page.goto(feedPath);
        await describe(page, "Rank", editor => editor.getByRole("combobox").selectOption("platinum-2"));
        await describe(page, "Age", editor => editor.getByLabel("Your age").fill("17"));

        await expect(card(page, "ValorantTester").locator(".fact-miss")).toHaveText([/^Doesn't fit:Age\s\d+$/]);
    });

    test("misses a group that wants a microphone when the player doesn't say they use one", async ({ page }) => {
        await page.goto(feedPath);
        await describe(page, "Rank", editor => editor.getByRole("combobox").selectOption("platinum-2"));

        await expect(card(page, "Night Owls").locator(".fact-miss")).toHaveText(["Doesn't fit:Microphone required"]);
    });

    test("fits two players whose ranks are near on one ladder, leaving the others unmarked", async ({ page }) => {
        await page.goto("/games/overwatch");
        await describe(page, "Tank rank", editor => editor.getByRole("combobox").selectOption("emerald-3"));
        await describe(page, "DPS rank", editor => editor.getByRole("combobox").selectOption("bronze-5"));

        await expect(feedOrder(page).first()).toHaveText(/^Fits you\s*1$/);
        await expect(card(page, "OverwatchTester").locator(".fact-fit")).toHaveText(["Fits:Tank rank Emerald 3"]);
        await expect(card(page, "OverwatchTester").locator(".fact-miss")).toHaveCount(0);
        await expect(card(page, "OverwatchTester")).toContainText("DPS rank Emerald 3");
    });
});

// Hours the viewer gives go with their browser's zone, which Postgres has to know to move
// the posts' hours into it. ValorantTester is online 19:00–23:00 in Zagreb; each viewer's
// hour below falls in that once moved into the viewer's zone, and outside it as it stands.
async function describeHours(page: Page, from: string, to: string) {
    await describe(page, "Usually online", async editor => {
        await editor.getByLabel("From").selectOption(from);
        await editor.getByLabel("To").selectOption(to);
    });
}

const valorantTesterHours = (page: Page) =>
    card(page, "ValorantTester").locator(".fact-fit, .fact-miss").filter({ hasText: "–" });

// Chromium reports India's zone by its old name, which Postgres doesn't know.
test.describe("a browser that reports its zone by an old name", () => {
    test.use({ timezoneId: "Asia/Calcutta" });

    test("has the feed's hours moved into its zone", async ({ page }) => {
        await page.goto(feedPath);
        expect(await page.evaluate(() => Intl.DateTimeFormat().resolvedOptions().timeZone)).toBe("Asia/Calcutta");
        await describeHours(page, "00:00", "01:00");

        await expect(valorantTesterHours(page)).toHaveClass(/fact-fit/);
    });
});

// A browser from before Kyiv's rename knows its zone only as Europe/Kiev, so that is the
// name its hours are shown by.
test.describe("a browser that knows its zone only by an old name", () => {
    test.use({ locale: "en-GB" });

    test("has the feed's hours moved into its zone, and shown in it", async ({ page }) => {
        await reportZone(page, "Europe/Kiev", ["Europe/Kyiv"]);
        await page.goto(feedPath);
        await describeHours(page, "23:00", "00:00");

        await expect(valorantTesterHours(page)).toHaveClass(/fact-fit/);
        await expect(valorantTesterHours(page)).toContainText("20:00–00:00");
    });
});

// A zone neither the list nor Postgres knows goes as none, and the hours are compared as
// they stand.
test.describe("a browser that reports a zone nobody knows", () => {
    test("is shown the feed, its hours unmoved", async ({ page }) => {
        await reportZone(page, "Mars/Olympus_Mons");
        await page.goto(feedPath);
        await describeHours(page, "23:00", "00:00");

        await expect(valorantTesterHours(page)).toHaveClass(/fact-miss/);
        await expect(feedOrder(page)).toContainText(["ValorantTester", olderPosts, "ExpiredTester"]);
    });
});

// LeaderlessTester's group Last Call in Counter-Strike 2, Ranked, wants a player who can lead
// and uses a microphone.
test.describe("a group that wants an in-game leader", () => {
    test("misses a player who can't lead and fits one who can", async ({ page }) => {
        await page.goto("/games/counter-strike-2");
        await describe(page, "Looking for", editor => editor.getByLabel("Ranked").check());
        // Wingman rank fits beside the player's chips once they are measured, after which
        // More stays where it is.
        await expect(page.getByRole("button", { name: "Wingman rank", exact: true })).toBeVisible();
        await page.getByRole("button", { name: "More", exact: true }).click();
        await describeMicrophone(page);

        const group = card(page, "Last Call");
        await expect(group.locator(".fact-fit")).toHaveText(["Fits:Ranked", "Fits:Microphone required"]);
        await expect(group.locator(".fact-miss")).toHaveText(["Doesn't fit:Needs an in-game leader"]);

        await page.getByRole("button", { name: "In-game leader", exact: true }).click();
        await expectSettled(page);

        await expect(group.locator(".fact-fit"))
            .toHaveText(["Fits:Ranked", "Fits:Microphone required", "Fits:Needs an in-game leader"]);
        await expect(group.locator(".fact-miss")).toHaveCount(0);
    });
});

// Contestor's Valorant Open II has the top of Valorant's feed from December 2 until its
// results, at 11:59 pm EST on December 5. The browser's clock is set to each time, so the
// card is checked whatever the day the suite runs.
test.describe("a featured card", () => {
    const featured = (page: Page) => page.getByRole("region", { name: "Valorant Open II" });

    test("sits above the posts, labelled, with the partner's logo and link", async ({ page }) => {
        await page.clock.setFixedTime(new Date("2026-12-06T04:58:00Z"));
        await page.goto(feedPath);

        const card = featured(page);
        await expect(card).toBeVisible();
        await expect(page.locator(".featured + .feed")).toHaveCount(1);
        await expect(card.getByText("Event", { exact: true })).toBeVisible();
        const logo = card.getByRole("img", { name: "Contestor" });
        await expect.poll(() => logo.evaluate((image: HTMLImageElement) => image.complete && image.naturalWidth > 0))
            .toBe(true);
        const link = card.getByRole("link", { name: "Register on Contestor" });
        await expect(link).toHaveAttribute("href", "https://contestor.gg/valorant-open");
        await expect(link).toHaveAttribute("rel", "sponsored noopener");
    });

    for (const [when, time] of [["before it starts", "2026-12-01T23:59:00Z"], ["once it ends", "2026-12-06T04:59:00Z"]]) {
        test(`is gone ${when}`, async ({ page }) => {
            await page.clock.setFixedTime(new Date(time));
            await page.goto(feedPath);
            await expectSettled(page);
            await expect(page.locator(".featured")).toHaveCount(0);
        });
    }

    test("shows on its own game's feed only", async ({ page }) => {
        await page.clock.setFixedTime(new Date("2026-12-04T12:00:00Z"));
        await page.goto("/games/dota-2");
        await expectSettled(page);
        await expect(page.locator(".featured")).toHaveCount(0);
    });
});
