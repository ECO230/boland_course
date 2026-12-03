# Week 13 slides

`week_13.qmd` follows the `Week13_Slides.pptx` reference (the May 2025 copy),
with the instructor's November 30 and December 3 revisions. The deck has the normal course
title slide, three section dividers, and 29 content slides. The sections are
Analytics and Forecasting, Machine Learning, and Experimental Design.
Original photographs and participant/treatment
artwork are in `media/images`; existing identical assets are reused.

The PowerPoint's 4:3 compositions fit proportionally inside the normal
1050 by 700 course Reveal canvas. SVG shapes and HTML text preserve the
original diagram positions, equations, labels, and talking points without
flattening the slides to screenshots. The title uses the shared course format.
Feature engineering and labeled data have separate slides, followed by the
sigmoid example.

`week_13.css` contains only the source-composition and animation styles.
`week_13.js` steps through illustrative bounding-box guesses and numeric arrays.
The white prediction initially selects a lower-left region, changes on adjustment,
and makes five visible updates on repetition before matching the red labeled answer.
The RGB-style bracketed arrays follow the feature-engineering example, including
the ellipses between pixel rows. The source HTML itself starts with the off-target
guess, so the first reveal also works before the animation script initializes.
The versioned stylesheet header and script URL refresh cached preview assets.
The arrays and coordinates are schematic teaching values. Reverse navigation
cancels pending steps and restores the corresponding guess. Print output uses
the final answer. Reduced-motion preferences disable smooth movement while
preserving all five timed teaching steps and their changing example values.
Reveal fragments
recreate the click builds on source slides 3, 8, 12, and 14. The enlarged
facial-recognition diagram reveals input, prediction, adjustment, and repetition
in that order. The linked TensorFlow Playground matches the Week 13 Canvas
sources. Subsequent face-encoding slides show the trained network in grayscale.
The December 3 classification revision combines the lung CT image and classification
methods on one slide. The separate medical-image slide is removed. All three
original highlighted regions appear together on click at their original image
coordinates. The same seven classification methods remain below the image.
The ROC comparison shows perfect separation and overlapping scores on one slide.
Its threshold, generic true-positive/true-negative and false-positive/false-negative
labels, error regions, and ROC operating points appear together on click.
The overlapping ROC is calculated from the two illustrative score distributions.
Speaker notes distinguish perfect separation from overfitting and connect
generalization to performance on new data.

Clustering starts with neutral dots and reveals
the original group colors on click. Source slides 29 and 30 retain their
automatic two-second fades. The PowerPoint wipes and motion path use browser
equivalents.

Render `week_13.qmd` specifically. Its declared resources copy the SVG-linked
images and JavaScript into the output. For isolated previews, stage this
directory and `shared/styles/boland-reveal.scss` on S: as described in
`docs/SCRATCH_STORAGE.md`.
