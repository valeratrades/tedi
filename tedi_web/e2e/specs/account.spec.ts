import { readFileSync, writeFileSync } from "node:fs";

import { expect, type Page, test } from "@playwright/test";

test.skip(({ viewport }) => viewport!.width < 768, "the shelves are behind a sheet");

const panel = (page: Page) => page.getByRole("dialog", { name: "Account" });
const row = (page: Page, text: string) => panel(page).locator("div.h-7", { hasText: text });
const CONNECTIONS = "/tmp/tedi-e2e-specs/connections.json"; // stack.ts' E2E_HOME
/** `viewer`'s GitHub, as their gate account holds it; none: not connected. */
const connect = (viewer: string, github: { login: string; token: string } | null) => {
  let held: Record<string, unknown> = {};
  try {
    held = JSON.parse(readFileSync(CONNECTIONS, "utf8"));
  } catch {} // nobody connected yet
  if (github) held[viewer] = github;
  else delete held[viewer];
  writeFileSync(CONNECTIONS, JSON.stringify(held));
};

test("a viewer's GitHub is the connection their account holds: what it reaches is theirs, and goes with it", async ({ page }) => {
  await page.goto("/");
  const { viewer } = await (await page.request.get("/api/setup")).json();
  connect(viewer, null);
  await page.reload();
  const account = page.locator("aside").getByRole("button", { name: "Account" });
  await expect(account).toContainText("Connect GitHub");
  await expect(page.locator('a[href*="issue="]')).toHaveCount(0); // nothing is anyone's without a connection

  connect(viewer, { login: "ann", token: "tok-ann" });
  await page.request.post("/api/refresh", { data: {} }); // as concierge announces a connection changed
  await page.reload();
  await account.click();
  const p = panel(page);
  await expect(p).toContainText("@ann");
  await expect(row(page, "1 repo").filter({ hasNotText: "not pulled" })).toContainText("pulled", { timeout: 20_000 });
  await p.getByRole("button", { name: "Close" }).click();

  await page.keyboard.press("Control+k");
  await page.keyboard.type("Private note");
  await expect(page.getByText("#1 Private note")).toBeVisible();
  await page.keyboard.press("Escape");

  connect(viewer, null);
  await page.reload();
  await account.click();
  await expect(p).toContainText("no GitHub is connected to your account");
  await p.getByRole("button", { name: "Close" }).click();
  await page.keyboard.press("Control+k");
  await page.keyboard.type("Private note");
  await expect(page.getByText("#1 Private note")).toHaveCount(0);
});
