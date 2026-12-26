# Stage 2 independent review

Reviewed bbeb1b0e3c2dc29f1546624cdbebfde4e33c798c. Both audit findings
and the separate formatter benchmark survived. Neither test gap establishes
a defect in the shipped mode. The CI note reports no measured win and
proposes no concrete change for scoring.

I ran the source-loaded Cort command in audit.md with Emacs 30.1 and the
Cort and ansi revisions from baseline.json. All 15 tests passed before
mutation. Each regression below was confined to an Emacs process.

## T1 survived | Cleanup outside a narrowed row

In dired-lsi-tests.el:51-77 the docs row contains the only package overlay.
The unrelated overlay checks ownership. It cannot detect a missed package
overlay. Refresh already widens before cleanup (dired-lsi.el:143-149),
but disabling the mode calls teardown directly (lines 256-274). The
major-mode-change test also runs without narrowing.

I restricted cleanup at lines 94-99 to the accessible region. All 15 tests
passed. In a separate listing I confirmed descriptions for docs and extra,
narrowed to docs, disabled the mode and widened. The original left no
descriptions. The mutation left extra visible. Check both rows before
narrowing and retain the existing whole-buffer and unrelated overlay checks.

## T2 survived | Missing overlays compare equal

I changed the unchanged-tick path at dired-lsi.el:167-170 to clear package
overlays. The listing-edit test returned (t 0 (" / Second")). Its later
count caught the loss, but the identity comparison still returned t. The
inserted-subdirectory test also errored.

I then cleared overlays only when the tick was unchanged and exactly one
package overlay existed. Both lookups around movement were empty and all
15 tests passed. The listing edit repopulated both rows before the count.
In dired-lsi-tests.el:114-119, require a live overlay in the current buffer
before movement and keep the identity check afterward.

## 10wh survived | Multiline formatting only

I repeated the 10wh.md full formatter benchmark with alternating AB and BA
order, starting with AB. The original literal replacement and split-string
with empty fields retained plus mapconcat produced equal text and properties.
Across 20 pairs with GC before each timing, the geometric mean ratio was
1.9598x. The lower endpoint of the two-sided 95% interval was 1.7957x using
the paired log ratios and t multiplier from 10wh.md.

The 100-column fixture repeats a text line and blank line 10,000 times.
Fourteen additional comparisons covered both single-line settings with
empty, LF-only, single-line, leading LF, repeated and trailing LF, Unicode
and propertized inputs, a wide separator and a propertized literal spacer
with a tab. All matched. Preserve literal padding and empty fields.
This result applies to dired-lsi.el:128-139 on the stress input. The
listing tick can skip formatting altogether. Typical directory latency,
file I/O, redisplay and memory savings remain unmeasured.

## Scope and safeguards

The six CI versions each run make test once. The four action tags match
actions.lock. The cancellation estimate assumes pending work and provides
no observed savings. No cache, timeout or cancellation change is justified
by these measurements. No timeout or cancellation victim sleeps were found.

Checked the API inventory against the definitions, hooks, callers and README
examples. Preserve the feature, group, commands, mode variable and hook,
history, face, options and obsolete spacer alias. No downstream migration
is needed. Only these reports changed.

WORKFLOW_ACTIONS_LOCK_NEEDED: no
