---
name: web-ui
description: Baseline for web UI — component kit, theming, dark mode, settings toggles, menus, sheets, dialogs, toasts. Use when setting up a web project's UI, adding or restyling components, or deciding any look-and-feel detail that isn't specific to the product.
---

# Web UI baseline

Spend design effort on what makes the product distinct; everything else comes from an established kit, taken as is.

## Kit

- Svelte: **shadcn-svelte** (bits-ui + Tailwind), set up with its own `init`. React: shadcn/ui, the same system.
- A static page or tiny tool with no framework: no kit — CSS tokens on `:root` plus `prefers-color-scheme`.
- Take the kit's defaults: spacing, radii, typography, focus rings, motion, keyboard handling.
  Use its menus, context menus, sheets/drawers, dialogs, toasts and command palette instead of hand-made ones.
- Adding a component means `add`-ing the kit's, then adjusting the copy in the repo — not writing one from scratch.
- Custom UI only where the product is unique; there, build from the kit's tokens so it still fits.

## Theme

- **Follow the system appearance** (mode-watcher in Svelte, default `system`). No in-app switch by default —
  Apple's HIG advises against app-specific appearance settings, and following the OS is enough almost always.
- Add a switch only for a concrete product reason (e.g. long reading or image work where people want it
  to differ from the OS). Then: a labelled System / Light / Dark choice in settings, `System` as default —
  not an icon that cycles.
- **Dark depends on how long people stay.**
  - **Apps and web apps used for long stretches** (native, tools people work in all day): black, as on iOS —
    pure-black base for OLED, raised surfaces slightly grey so layering stays visible.
  - **Websites** (landing, marketing, docs, short visits): no pure black and no pure white.
    Use a dark base with a hint of the brand hue (around `oklch(0.16 0.01 <hue>)`), slightly lighter surfaces,
    and off-white text (`oklch(0.96 0.005 <hue>)`). The light theme likewise uses a faint tint rather than plain `#fff`.
  - A product with both (a landing page in front of an app) themes each part by this rule.

  Black for apps — override the kit's dark tokens (shadcn names shown):

  ```css
  .dark {
    --background: oklch(0 0 0);
    --card: oklch(0.17 0 0);
    --popover: oklch(0.2 0 0);
    --muted: oklch(0.2 0 0);
    --border: oklch(0.27 0 0);
  }
  ```

  No separate "OLED" option.

## Websites and landing pages

The kit's restraint suits app screens, not a page that must hold attention for its first seconds.
A landing page is product-specific by definition — spend design effort there:
- A clear visual lead: one strong hero (headline, a short promise, the primary action, an image or live product preview), not a stack of equal cards.
- Guide the eye: one primary action per section, progressive reveal, visual rhythm between sections — not a manual of text blocks.
- Motion with a purpose: subtle entrance and scroll-reveal animations, a looping product demo or animated illustration;
  always honour `prefers-reduced-motion`.
- Still built from the kit's tokens and components, so the step from the landing page into the app feels like one product.

## Deviating

A product that departs from this records the departure and its reason in its own docs or CLAUDE.md,
so the next session doesn't "fix" it back.
