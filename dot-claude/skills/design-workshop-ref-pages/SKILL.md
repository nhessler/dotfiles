---
name: design-workshop-ref-pages
description: Workshop hard-to-reach UI states (post-email panels, error states, session-gated views) by building temporary REF pages or previews that render real components with their states forced visible. Use when designing or restyling UI states that normally require a multi-step flow (email round-trip, login, form submission) to reach, or when the user asks to "workshop" a view, see a state without the full flow, or build sample/reference pages for design iteration. Applies across stacks — the state-forcing mechanics differ by where state lives (client vs server).
---

# Design-Workshop REF Pages

Temporary scratch pages that render **real components** inside **real
page chrome** with their hard-to-reach states forced visible — so states
can be design-iterated on hot reload without walking the full flow
(email round-trips, auth, multi-step forms) each time.

## Universal principles (any stack)

1. **Render the real thing.** Mount the genuine component / template /
   partial — never copy its markup into the REF page. Restyles then show
   up on the REF page immediately; copies drift.
2. **Copy the real chrome.** Layout, header, wrappers, cards, and the
   exact theming props/assigns the real page passes. Design decisions
   only hold in authentic context. Blank out analytics.
3. **Force the state from outside the component.** Never add preview
   branches inside production components — the forcing lives in the REF
   page (or dev route) only.
4. **Prefer live states over faked ones.** A bogus token/id sent to the
   real backend in test/sandbox mode produces the genuine error state —
   real round-trip, real copy, zero mocking. Force-show only states that
   can't be produced live (e.g. a success state that instantly
   redirects).
5. **One state per page; toggles for comparison.** Avoid mounting two
   instances with colliding element ids. For multi-state components, add
   small buttons that flip states one at a time, the way a visitor
   experiences them.
6. **Mark as scratch, and keep it out of production** (see the shipping
   rules at the end — they differ by stack).

Check the ecosystem first: many stacks have institutionalized this
pattern — **Storybook** (JS components), **ViewComponent previews /
Lookbook** (Rails), **Phoenix Storybook**, **Rails mailer previews**
(`/rails/mailers` is exactly REF pages for email). If the project
already uses one, build the preview there instead of hand-rolling.

## Forcing the state — pick by where the state lives

### A. Client-state apps (Astro / static sites / SPAs)

State lives in the browser (sessionStorage gates, URL params), so REF
pages are ordinary pages plus page-level scripts. In Astro the script
timing is the whole trick: component `<script>` tags become **deferred
module scripts** (run after parsing); page-level `<script is:inline>`
runs at **parse time**, before them.

**Parse-time — prepare the world before the component wakes:**

```html
<script is:inline>
  // Seed session state so the component's gate passes instead of
  // redirecting away:
  sessionStorage.setItem('cfp_email', 'workshop@example.com');
  sessionStorage.removeItem('cfp_speaker');

  // Or inject URL params before a component reads location.search:
  if (!new URLSearchParams(location.search).get('token')) {
    history.replaceState(null, '', location.pathname + '?token=ref-sample');
  }
</script>
```

**Load-time — flip the state after the component has wired up:**

```html
<script is:inline>
  window.addEventListener('load', () => {
    document.getElementById('the-form')?.classList.add('hidden');
    const email = document.getElementById('panel-email');
    if (email) email.textContent = 'workshop@example.com';
    document.getElementById('the-panel')?.classList.remove('hidden');
  });
</script>
```

**State toggles:**

```html
<button type="button" data-ref-state="state-pending" class="underline">pending</button>
<script is:inline>
  const STATES = ['state-pending', 'state-success', 'state-error'];
  document.querySelectorAll('[data-ref-state]').forEach((btn) => {
    btn.addEventListener('click', () => {
      STATES.forEach((id) =>
        document.getElementById(id)?.classList.toggle('hidden', id !== btn.dataset.refState),
      );
    });
  });
</script>
```

Put all workshop pages under a **top-level `/ref` route tree that
mirrors the real routes** they workshop (`/ref/cfp/review/tally` ⇄
`/cfp/review/tally`), with `/ref/index.astro` a grouped link list of
every workshop set. Title each `REF — <state>` with an on-page "REF
page · scratch" banner. **Gitignore the whole tree**
(`**/src/pages/ref/`) so it can never be committed or deployed — one
place to find them, one directory to delete, one ignore line. (Mirroring
routes keeps relative imports at the same depth as the real page, so
components mount unchanged.)

### B. Server-rendered apps (Rails / Phoenix / Django / SSR)

State lives server-side (session, DB), so forcing it is a server-side
move — do NOT hunt for client script tricks:

- **Dev-only preview routes**: a `/dev/ref/...` namespace mounted only
  in the dev environment (one router line in Rails/Phoenix), whose
  controllers/views render the real template or partial with
  **fabricated assigns/props** for each state.
- **Fixture/factory seeding**: log in as a canned user already in the
  target state (factories/seeds), instead of manipulating storage.
- **Ecosystem preview tooling** where it exists (see list above) — a
  Lookbook/Storybook entry is a REF page with an index, toggles, and
  prod-exclusion already solved.
- The live-error principle still applies: point the preview at the real
  service in test/sandbox mode with a bogus token rather than stubbing
  the failure.

## Workshop, then ship clean

Iterate on the **shared components** (never the REF page's own markup)
until the user is happy. Then:

- **Static/client stacks: gitignore the `/ref` tree, and remove it
  before merge.** Anything under `src/pages/` builds into the deployed
  site, so gitignoring (`**/src/pages/ref/`) is the hard guarantee it
  never ships even if you forget to clean up; deleting the directory is
  the routine cleanup done as part of — but before — each merge. The
  pages are dev-only and untracked, so the only tracked artifact is the
  gitignore line. (Do NOT rely on "delete before cutover" alone — an
  untracked-but-on-disk page still serves in dev and is easy to forget;
  the gitignore is what makes it safe.)
- **Server stacks: dev-env-gated routes/previews may stay** — they never
  ship — but keep them healthy or delete them once stale.

## Companion technique: flow maps

When the workshop is about a *flow* rather than a single view, map it
first as a Mermaid diagram in a scratch `FLOWS.md`: squares = pages/URLs,
diamonds = actions/decisions, dashed arrows = hops through the user's
inbox. Draw the current flow, agree on it, then draw the proposed flow in
the same notation for a visual diff. GitHub renders Mermaid natively;
mermaid.live for quick previews. Scratch file — delete once the flow
ships.
