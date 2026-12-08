# Week 14 ethics slides

`week_14.qmd` is the approved conversion of the eight-slide `D14_Slides.pptx`
in the original Canvas course export. It replaces the earlier expanded QMD
adaptation with the original sequence and examples:

1. Title, using the shared course title format and Mike Boland's name.
2. Respondents, researchers, decision makers, and informed consent.
3. The trolley problem, with the original image and both video links.
4. Automaker and insurer data sharing.
5. Dip Dopson / Chip Dipson and inferred identities.
6. Jeffandrew, automated profile tags, and an intern's database access.
7. Healthcare billing predictions.
8. The original seven research ethics questions.

The four scenarios retain black backgrounds, white text, and yellow italic
discussion questions. Minor punctuation and grammar edits preserve their
substance. The relationship diagram is editable SVG text and arrows. The
original trolley image is in `media/images/trolley-problem.png`.
There are no timed builds in the source PowerPoint, and none were added.

The deck uses the course Reveal theme and its normal 1050 by 700 canvas.
`week_14.css` contains only the local diagram, image, and scenario formatting.
The public deck is served at
<https://eco230.github.io/boland_course/week14/week_14.html> and listed as
Week 14 in the Slides menu. Canvas sections 4, 11, and 12 use the usual
Week 14 Slides page and Week 14 Slides - Link pair under Lecture. The Canvas
slide page and direct-link entries are published. Parent-module and course
publication settings are preserved separately.

To verify or reapply this publication state, use
`../eco230-canvas-ops/canvas/scripts/publish-slide-links.ps1` with
`canvas/manifests/slide-links-week14.json` and a new S: run directory.
The original `sync-slide-links.ps1` workflow is for creating unpublished pairs.

Render the specific QMD, using the RStudio-bundled Quarto executable. Follow
`docs/SCRATCH_STORAGE.md` for the isolated S: build. The reviewed preview is
served at <http://127.0.0.1:8814/week14/week_14.html> from
`S:/codex-scratch/boland_course/canvas/work/week14-ethics-draft-20261208/build/_site`.

## Link review: December 8, 2026

The Week 14 preparation page has the same reading links in Canvas sections
4, 11, and 12, without unresolved template variables. Each section's
`EthicalConsiderations.pdf` downloads successfully, has a PDF signature, and
matches the original course-export file by SHA-256. The file metadata reports
it unlocked and visible. The preparation pages were published in all three
sections on December 8, 2026.
The licensed excerpt stays in Canvas and is not copied into public sources.

| Material | Result |
| --- | --- |
| TED: Cathy O'Neil, *The Era of Blind Faith in Big Data Must End* | HTTP 200, matching talk title. |
| Slate: *What's Even Creepier Than Target Guessing That You're Pregnant?* | HTTP 200; article opens in Chrome. |
| APM Reports: *Under a Watchful Eye* | HTTP 200, matching article and audio page. |
| Forbes: *Four Unethical Uses of AI in Recruitment* | Article still indexed at the original publisher, but direct requests return 403 and Chrome shows a verification barrier. Full student access cannot be guaranteed. |
| Brookings: *Credit Denial in the Age of AI* | HTTP 200, matching article. |
| Guardian: *Digital Contact Tracing Will Fail Unless Privacy Is Respected, Experts Warn* | HTTP 200, matching article. |
| Optional NPR job-market reading | Automated request returns 403, but the original article and transcript open in Chrome. |
| Optional Forbes social-credit reading | Article remains indexed at the publisher; direct request returns 403. Treat as an access limitation, not a confirmed dead URL. |
| Original YouTube link `vfIdNV22LQM` | YouTube oEmbed returns the matching title, *The Good Place - The Trolley Problem*. |
| Original YouTube link `DtRhrfhP5b4` | YouTube oEmbed returns the matching title, *The Trolley Problem \| The Good Place \| Comedy Bites*. |

No confirmed dead reading URLs were found. The Forbes verification barrier
is the outstanding access issue. Video metadata checks confirm that the
videos exist; they do not establish playback availability on every classroom
network. Reading sources and Canvas content were not changed by this draft.

Detailed HTTP and Canvas read-only check receipts are in the S: run directory
beside the preview build. They are not website assets.
