import { type Browser, expect, type Page, test } from "@playwright/test";

test.skip(({ viewport }) => viewport!.width < 768, "the shelves are behind a sheet");

const named = (page: Page) => page.getByRole("button", { name: "Workspace menu" });
const search = (page: Page) => page.getByRole("textbox", { name: "Search", exact: true });
const library = async (page: Page) => (await page.request.get("/api/library")).json();
const sharing = (page: Page) => page.getByRole("button", { name: "Share", exact: true });
/** Another viewer, who never opened the board: a seeded one holds the ids of the owner's copy. */
const another = async (browser: Browser, baseURL: string) => {
  const context = await browser.newContext({ baseURL, viewport: { width: 1440, height: 900 } });
  await context.addCookies([{ name: "viewer", value: `fresh-${Math.random().toString(36).slice(2)}`, url: baseURL }]);
  return context.newPage();
};
const row = (page: Page, name: string) => page.locator("aside").getByRole("link", { name, exact: true }).locator("xpath=..");

test("a workspace shared by its address is one its writers edit live, its readers watch, and everyone on it shows on its row", async ({ page, browser, baseURL }) => {
  await page.goto("/");
  await expect.poll(() => page.evaluate(() => location.search)).toMatch(/^\?ws=\w{8}$/);
  const name = (await named(page).textContent())!.trim();
  const { viewer } = await (await page.request.get("/api/setup")).json();
  const address = `/?ws=${viewer}/${new URL(page.url()).searchParams.get("ws")}`; // what "Copy link" copies

  const bob = await another(browser, baseURL!);
  await bob.goto(address);
  await expect(bob.getByText("lets nobody into", { exact: false })).toBeVisible();

  await sharing(page).click();
  await page.getByRole("button", { name: "Can edit", exact: true }).click(); // what the link lets one in as: the members' come below it
  await expect.poll(async () => (await library(page)).access?.[name]?.link).toBe("Writer");
  await bob.goto(address);
  await expect(named(bob)).toHaveText(name);
  await page.getByRole("button", { name: "Can view", exact: true }).first().click();
  await expect.poll(async () => (await library(page)).access?.[name]?.link).toBe("Reader");

  const carol = await another(browser, baseURL!);
  await carol.goto(address);
  await expect(named(carol)).toHaveText(name);

  await search(bob).fill("is:open t:bug");
  await expect.poll(async () => (await library(page)).workspaces[name].lens.search).toBe("is:open t:bug");
  await expect(search(page)).toHaveValue("is:open t:bug"); // live, on the owner's screen
  await expect(search(carol)).toHaveValue("is:open t:bug"); // and the reader's

  await search(carol).fill("is:pr");
  await bob.waitForTimeout(1500); // past the autosave
  expect((await library(page)).workspaces[name].lens.search).toBe("is:open t:bug");
  await expect(search(bob)).toHaveValue("is:open t:bug"); // landed, as its writer made it

  await expect(row(page, name).locator("[title^='@']")).toHaveCount(3);
  await expect(row(bob, name).locator("[title^='@']")).toHaveCount(3);
  await page.keyboard.press("Escape");
  await page.screenshot({ path: "out/share-owner.png" });
  await sharing(bob).click();
  await bob.screenshot({ path: "out/share-member.png" });
});
