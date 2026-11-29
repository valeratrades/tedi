import { expect, type Locator, type Page, test } from "@playwright/test";

test.skip(({ viewport }) => viewport!.width < 768, "the shelves are behind a sheet");

const at = (page: Page) => page.evaluate(() => location.pathname + location.search);
const shelf = (page: Page, name: string) => page.locator("aside").getByRole("link", { name, exact: true });
const tab = (page: Page, name: string) => page.locator(`.tl-tab[data-panel="view:${name}"]`);
const ISSUE = /[?&]issue=service-arb\/[\w.-]+\/\d+/;
const card = (page: Page) => page.locator('a[href*="issue=service-arb/"]').first();

test("a bare address is the screen as left, then names it", async ({ page }) => {
  await page.goto("/");
  await expect.poll(() => at(page)).toMatch(/^\/view\/\w{8}\?ws=\w{8}$/);
  await expect(tab(page, "Release checklist")).toBeVisible();
});

test("a view has an address: its link, Back, and a tab of its own", async ({ page, context }) => {
  await page.goto("/");
  await expect.poll(() => at(page)).toMatch(/^\/view\//);
  const first = await at(page);
  await shelf(page, "kanban").click();
  await expect.poll(() => at(page)).not.toBe(first);
  const kanban = await at(page);
  expect(kanban.split("?")[0]).not.toBe(first.split("?")[0]);
  await page.goBack();
  await expect.poll(() => at(page)).toBe(first);
  await page.goForward();
  await expect.poll(() => at(page)).toBe(kanban);

  const [own] = await Promise.all([context.waitForEvent("page"), shelf(page, "kanban").click({ modifiers: ["ControlOrMeta"] })]);
  await expect(tab(own, "kanban")).toBeVisible();
  expect((await at(own)).split("?")[0]).toBe(kanban.split("?")[0]);
});

test("a click on an issue's number copies its link, on a card and in its panel, as does one on its title there", async ({ page, context }) => {
  await context.grantPermissions(["clipboard-read", "clipboard-write"]);
  await page.goto("/");
  await expect.poll(() => at(page)).toMatch(/^\/view\//);
  const copied = async (number: Locator) => {
    const before = await at(page);
    await page.evaluate(() => navigator.clipboard.writeText(""));
    await number.click();
    await expect.poll(() => page.evaluate(() => navigator.clipboard.readText())).toMatch(new RegExp(`^https://github\\.com/.+/issues/${(await number.textContent())!.slice(1)}$`));
    expect(await at(page)).toBe(before);
  };
  await copied(card(page).locator("..").getByRole("button", { name: /^#\d+$/ }));
  await card(page).click();
  await expect.poll(() => at(page)).toMatch(ISSUE);
  const panel = page.locator("div.\\@container").filter({ has: page.getByRole("button", { name: "Copy its link" }) });
  await copied(panel.getByRole("button", { name: /^#\d+$/ }).first());
  const number = (await panel.getByRole("button", { name: /^#\d+$/ }).first().textContent())!.slice(1);
  const title = panel.getByRole("heading", { level: 2 });
  await page.evaluate(() => navigator.clipboard.writeText(""));
  await title.click();
  await expect.poll(() => page.evaluate(() => navigator.clipboard.readText())).toMatch(new RegExp(`/issues/${number}$`));
  await page.getByRole("link", { name: "isolate alerting mechanics" }).click(); // no pull request: its title is edited in place
  await expect(title).toHaveText("isolate alerting mechanics");
  await page.evaluate(() => navigator.clipboard.writeText(""));
  await title.dblclick();
  await expect(panel.locator("input.text-h2")).toBeFocused();
  await page.waitForTimeout(500);
  expect(await page.evaluate(() => navigator.clipboard.readText())).toBe("");
});

test("a picked issue is in the address, over the view it was picked from", async ({ page }) => {
  await page.goto("/");
  await expect.poll(() => at(page)).toMatch(/^\/view\//);
  const before = await at(page);
  await card(page).click();
  await expect.poll(() => at(page)).toMatch(ISSUE);
  const with_issue = await at(page);
  expect(with_issue.split("?")[0]).toBe(before.split("?")[0]);
  const float = page.locator(".tl-tab", { hasText: /#\d+ / });
  await expect(float).toHaveCount(1);

  await page.reload();
  await expect(float).toHaveCount(1);
  expect(await at(page)).toBe(with_issue);

  await page.goBack();
  await expect.poll(() => at(page)).toBe(before);
  await expect(float).toHaveCount(0);

  await page.waitForTimeout(1200); // past the autosave
  await page.goto("/");
  await expect.poll(() => at(page)).toBe(before);
  await expect(float, "what the address held is not what the screen was left as").toHaveCount(0);
});

test("a workspace is in the query, and a scope picked in it is an edit, not a move", async ({ page }) => {
  await page.goto("/");
  await expect.poll(() => at(page)).toMatch(/ws=/);
  const before = await at(page);
  await shelf(page, "Triage desk").click();
  await expect.poll(async () => new URL(page.url()).searchParams.get("ws")).toBe("TriageDk");
  await expect(tab(page, "kanban")).toBeVisible();
  const desk = await at(page);
  if (!(await page.getByPlaceholder("scope…").isVisible())) await page.getByRole("group", { name: "Scope", exact: true }).getByTitle("Change the scope").click({ position: { x: 8, y: 12 } });
  await page.getByPlaceholder("scope…").locator("xpath=ancestor::div[2]").getByRole("button", { name: /^ev-main/ }).click();
  const scope = page.getByRole("group", { name: "Scope", exact: true });
  await expect(scope.getByRole("navigation")).toHaveText("ev-main");
  expect(await at(page)).toBe(desk);
  await page.goBack();
  await expect.poll(() => at(page)).toBe(before);
  await expect(scope).toContainText("repo:service-arb/*");
});

test("an address with a scope of its own is none", async ({ page }) => {
  await page.goto("/?scope=EV");
  await expect(page.getByText("is no address on this board")).toBeVisible();
});

test("an address nothing has says so", async ({ page }) => {
  await page.goto("/view/nowhere1");
  await expect(page.getByText("no view nowhere1 here")).toBeVisible();
  for (const none of ["/view/nowhere1/nowhere2", "/builder"]) {
    await page.goto(none);
    await expect(page.getByText(`${none} is no address on this board`)).toBeVisible();
  }
});
