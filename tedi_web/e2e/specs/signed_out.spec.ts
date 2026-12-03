import { expect, test } from "@playwright/test";

import { PORT } from "./playwright.config";

test.skip(({ viewport }) => viewport!.width < 768, "the shelves are behind a sheet");

test("let in signed out, one sees the board with nothing reached, keeps nothing, and is offered a sign-in", async ({ page }) => {
  await page.goto(`http://127.0.0.1:${PORT + 1}/`); // past the proxy, which signs everyone in
  const account = page.locator("aside").getByRole("button", { name: "Account" });
  await expect(account).toContainText("Sign in");
  await expect(page.locator('a[href*="issue="]')).toHaveCount(0);
  await account.click();
  await expect(page.getByRole("dialog", { name: "Account" })).toContainText("you are not signed in");
});
