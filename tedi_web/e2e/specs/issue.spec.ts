import { expect, type Page, test } from "@playwright/test";

test.skip(({ viewport }) => viewport!.width < 768, "the panel's sidebar is beside the conversation");

const open = async (page: Page, title: string) => {
  await page.goto("/");
  await page.getByRole("link", { name: title }).first().click();
  const panel = page.locator("[data-issue-panel]").filter({ has: page.getByRole("heading", { level: 2, name: title }) });
  await expect(panel).toBeVisible();
  return panel;
};

test("a comment is formatted by keys and the toolbar, previewed, and closes the issue with it", async ({ page }) => {
  const panel = await open(page, "isolate alerting mechanics");
  const composer = panel.locator("[data-composer]");
  const field = composer.locator("textarea");
  await expect(composer.getByRole("button", { name: "Close issue" })).toBeVisible();
  await field.fill("loud");
  await field.selectText();
  await field.press("ControlOrMeta+b");
  await expect(field).toHaveValue("**loud**");
  await composer.getByRole("button", { name: "Bold (Ctrl+B)" }).click();
  await expect(field).toHaveValue("loud");
  await composer.getByRole("button", { name: "Unordered list (Ctrl+Shift+8)" }).click();
  await expect(field).toHaveValue("- loud");
  await field.press("ControlOrMeta+Shift+p");
  await expect(composer.locator(".md li")).toHaveText("loud");
  await composer.getByRole("button", { name: "Write" }).click();
  await expect(field).toBeFocused();
  await expect(composer.getByRole("button", { name: "Close with comment" })).toBeVisible();});

test("b b marks it blocked by an issue picked, and the other end shows it blocking", async ({ page }) => {
  const panel = await open(page, "isolate alerting mechanics");
  await panel.hover();
  await page.keyboard.press("b");
  await expect(page.locator('[data-slot="key-hint"]')).toContainText("Mark as blocked by");
  await page.keyboard.press("b");
  const search = page.getByPlaceholder("Mark as blocked by…");
  await expect(search).toBeFocused();
  await search.fill("rebrand to explicit");
  await search.press("Enter");
  await page.keyboard.press("Escape");
  await expect(panel.getByRole("link", { name: /#23 rebrand to explicit conductor role/ })).toBeVisible();
  await expect(panel.getByText("No description")).toBeVisible(); // a ref of the blockers is the sidebar's, not the description's
  await panel.getByRole("link", { name: /#23 rebrand to explicit conductor role/ }).click();
  const other = page.locator("[data-issue-panel]").filter({ has: page.getByRole("heading", { level: 2, name: "rebrand to explicit conductor role" }) });
  await expect(other.getByRole("link", { name: /#19 isolate alerting mechanics/ })).toBeVisible();
});

test("Esc on an open key scope closes the scope, not the floating panel the keys were pressed over", async ({ page }) => {
  const panel = await open(page, "isolate alerting mechanics");
  await panel.hover();
  await page.keyboard.press("b");
  const hint = page.locator('[data-slot="key-hint"]');
  await expect(hint).toBeVisible();
  await page.keyboard.press("Escape");
  await expect(hint).toHaveCount(0);
  await expect(panel).toBeVisible();
});

test("? lists every key bound, the issue's among them", async ({ page }) => {
  const panel = await open(page, "isolate alerting mechanics");
  await panel.hover();
  await page.keyboard.press("?");
  const help = page.getByRole("dialog");
  for (const label of ["Assignees", "Labels", "Milestones", "Mark as blocked by", "Mark as blocking", "Quote reply"]) await expect(help).toContainText(label);
});
