# ADR-0005: Email when the last email is out of date

**Date:** 2026-12-22
**Discussion:** [lucas42/lucos_monitoring#339](https://github.com/lucas42/lucos_monitoring/issues/339)
**Supersedes:** [ADR-0003](0003-recovery-gated-on-alerted.md)

## Context

Monitoring decides whether to send an email by piecing together several things: whether the set of failing checks changed since the last poll, whether a deploy is in progress, a snapshot of what was failing when that deploy started, and a yes/no flag for whether we've emailed about this system.

None of those is quite the question that matters, which is *what does the reader already know?* Each gap between them has been a bug, and each fix has added another special case. The latest, [#332](https://github.com/lucas42/lucos_monitoring/pull/332), needed three rounds of corrections because each version could still repeat an alert or hide a failure when deploys overlapped.

Comparing today's code with the rule below turned up two cases where today's code **never sends an email about a real failure**:

- A deploy of `lucos_router` or `lucos_dns` never reports finishing, and another system broke while it was running.
- Something is already failing in the first results monitoring receives after it restarts, and stays that way.

It also repeats itself. Between 25 November and 22 December 2026, 17 of 301 alerts listed exactly the same failing checks as the alert before, with no recovery or monitoring restart in between.

## Decision

> **For each system, remember which checks the last email said were failing. When that's no longer true, send another.**

An all-clear is the same thing with an empty list: the last email said something was failing, and now nothing is.

Three rules cover deploys:

1. **While a system is deploying, send nothing about it.** When the deploy finishes, wait for fresh results, then compare them with the last email.
2. **While something a check depends on is deploying, a new failure of that check is hidden.** The system's other checks carry on as normal. A failure we've already emailed about isn't hidden, because the reader already knows.
3. **Never send an all-clear while a failure is hidden.** Wait until it recovers or can be reported.

A deploy that hasn't reported finishing after 10 minutes is treated as over, as it is today.

Every email lists everything currently failing on that system, apart from hidden failures. The wording, and the subject line that keeps a system's emails in one thread, don't change.

## What you'd see

"Same" means today's code sends the same emails.

### 1. One of two failing checks recovers

| What happens on `lucos_repos` | Email |
|---|---|
| `circleci` and `audit` fail | "2 failing checks: circleci, audit" |
| `circleci` recovers | "1 failing check: audit" |
| `audit` recovers | "Everything OK" |

**Same.** #339 suggested dropping the middle email. This ADR keeps it, because lucas42 said on [#330](https://github.com/lucas42/lucos_monitoring/issues/330) that it's useful to see which checks have cleared.

### 2. The all-clear

It's sent when nothing on the system is failing, if the last email said something was.

| What happens on `lucos_photos` | Email |
|---|---|
| `db-reachable` fails | "1 failing check: db-reachable" |
| `lucos_router` starts deploying, and `fetch-info` fails because of it | None: hidden |
| `db-reachable` recovers | None: `fetch-info` is still failing, so "Everything OK" would be wrong |
| `fetch-info` recovers | "Everything OK" |

If `fetch-info` were still failing after the router deploy, the next email would be "1 failing check: fetch-info" instead.

If the *only* failure was hidden and it recovers, there's no email at all, because there was never an alert to close.

**Nearly the same.** Today, the second row sends a repeat of the first email.

### 3. A check recovers, then fails again

Normally, each change is emailed: failing, "Everything OK", failing. **Same.**

If the second failure is hidden by a deploy of something it depends on:

| What happens on `lucos_repos` | Email |
|---|---|
| `fetch-info` fails | "1 failing check: fetch-info" |
| `lucos_dns` starts deploying | None |
| `fetch-info` recovers | "Everything OK" |
| `fetch-info` fails again | None: hidden |
| `lucos_dns` finishes, `fetch-info` still failing | "1 failing check: fetch-info" |

**Same.**

If `lucos_repos` *itself* is deploying, and a check we've emailed about recovers and fails again before the deploy ends, there's no email: the last one is still right. **Different:** today that sends a repeat.

### 4. Deploys, including overlapping ones

| What happens | Email under this rule | Today |
|---|---|---|
| `lucos_repos` is already failing `audit`, and `lucos_router` or `lucos_dns` deploys | None | Repeats the `audit` alert ([#329](https://github.com/lucas42/lucos_monitoring/issues/329)) |
| `lucos_repos` is already failing `audit`, and its own deploy breaks `circleci` | One, when the deploy finishes: "2 failing checks" | The same email, plus a repeat of the `audit` alert during the deploy |
| `lucos_repos` is failing two checks, and one recovers during its own deploy | One, when the deploy finishes | One, during the deploy |
| `lucos_router` and `lucos_dns` overlap. `fetch-info` breaks and stays broken. The router finishes first | One, when `lucos_dns` finishes | Two: one after each deploy |
| `lucos_router` and `lucos_repos` overlap. `fetch-info` breaks and stays broken | One, when both have finished, in either order | Same |

### 5. A deploy that never reports finishing

After 10 minutes, the next results are compared with the last email.

| What happened during the deploy | Email under this rule | Today |
|---|---|---|
| The deploying system broke | One | Same |
| The deploying system was already failing, and we'd emailed | None | Repeats the alert |
| `lucos_router` was deploying, and `lucos_photos` broke | One, about `lucos_photos` | **None, until something else changes** |

### 6. Monitoring restarts

The memory is lost, so monitoring no longer knows what it told you. **After a restart, it sends one alert for each system that's failing**, even if you'd had one before.

Repeating an alert is safer than assuming you know. The failure might have started while monitoring was down.

| What happens | Email under this rule | Today |
|---|---|---|
| `lucos_repos` is failing when monitoring restarts | One alert, then "Everything OK" when it recovers | Depends which results arrive first: either the same, or **no alert and no all-clear** |
| `lucos_repos` was failing, and recovered while monitoring was down | None, so that thread never gets its "Everything OK" | Same |

A system's results arrive from several places over the first minute or so. If it has several failures, that can mean more than one email, each listing more than the last. They share a thread.

In the four weeks measured, monitoring restarted 5 times. 4 alerts repeated what a system's last alert had said before the restart, so today's code usually repeats itself here too.

## What gets removed

- The snapshots of what was failing when a deploy started, including the extra ones #332 adds.
- The "have we emailed about this system" flag from ADR-0003. The remembered list replaces it.
- The separate check for whether the set of failing checks changed since the last poll.
- The separate decisions for "no deploy", "deploying", "deploy just finished" and "deploy timed out". They become one comparison.

The dashboard also uses the snapshots, to decide whether a deploying system is shown as failing or suppressed. It would use the remembered list instead: a system shows as failing if something we've emailed about is still failing.

What stays: the 10-minute limit, waiting for fresh results after a deploy, `dependsOn` ([ADR-0002](0002-polymorphic-dependson.md) and [ADR-0004](0004-monitoring-authored-dependson.md)), and the rules for how many bad results count as a failure.

**ADR-0003** is superseded in full, including its 2026-06-09 addendum. Its principle still holds: never send an all-clear for something we didn't alert about. The remembered list guarantees that without a separate flag.

## How this was tested

I built the rule in a throwaway copy and ran it against the 276 existing tests plus the 10 that #332 adds. I also ran 31 sequences of failures and deploys through both today's code and the new rule. The tables above come from those runs, with real system names put in.

**Three tests would change:**

| Test | Today | New rule | Why |
|---|---|---|---|
| `state_change_pre_existing_alerts_unsuppressed_test` | Emails about a check that was already failing when the deploy started | No email | The reader has already been told |
| `state_change_partitions_pre_existing_and_newly_failing_test` | As above, and records the new failure as hidden | Only records the new failure as hidden | Same reason |
| `suppress_snapshots_pre_existing_failures_test` | Checks the snapshot is taken | Deleted | There's no snapshot |

Every other test has the same expected result, including all 10 from #332. Some need their setup rewritten, because they describe the old snapshot or flag directly. One of #332's, `cascade_keeps_earlier_baseline_test`, passes but has nothing left to check, so it would go too.

The existing tests don't cover rule 3 (no all-clear while a failure is hidden): they still pass with it taken out. The implementation needs to add tests for it, and for the two missed alerts in Context.

## Consequences

### Positive

- The two missed alerts in Context are fixed, and so is #329.
- The behaviour can be explained in one sentence and checked against the inbox: if the last email is still true, silence is right.
- Overlapping deploys need no special handling.
- There's less to go wrong. In the prototype, the five files involved went from 544 lines of code to 434, not counting tests and comments. #332 takes them to 575.

### Negative

- **It rewrites the part that decides whether you hear about a failure.** A mistake here could be silent. The implementation needs a review from `lucos-site-reliability` as well as the usual code review.
- **Partial recoveries during a system's own deploy arrive later**, once the deploy finishes. All-clears already wait.
- **A restart always repeats alerts for whatever is failing.** If something has broken many systems at once, restarting monitoring sends an email for each of them.
- **It won't reduce the number of threads in your inbox.** The repeats it removes land in threads that already exist.
- **Deploys in progress are still forgotten when monitoring restarts**, so failures they cause can be emailed. That's unchanged.
- **Loganne changes too.** Its `monitoringAlert` events are sent alongside the emails, so the repeats disappear from there as well. Hidden failures are still recorded as `monitoringAlertSuppressed`.

### Grouping alerts that share a cause

[#302](https://github.com/lucas42/lucos_monitoring/issues/302) isn't covered here. This rule should make it no harder: it decides *whether* there's news about each system, and grouping would be a later step that combines that news into fewer emails.

## Alternatives considered

- **Take a check off the list when it recovers, without an email.** This was the wording in #339. It drops the partial-recovery emails lucas42 wants. It also leaves the list empty by the time everything has recovered, so the all-clear would need a separate flag.
- **Keep today's design and merge #332.** That fixes #329, but not the two missed alerts, and it adds a second set of snapshots. It's still a reasonable stopgap: this decision doesn't depend on whether #332 merges.
- **Save the list so it survives a restart.** That would avoid repeats after a restart, but it gives monitoring storage that can break or go stale. Four repeats in four weeks doesn't justify that.
- **Stay quiet after a restart about anything already failing.** It's quieter, but it would hide a failure that started while monitoring was down.

## Deferred work

The implementation is tracked in [#341](https://github.com/lucas42/lucos_monitoring/issues/341).

## Amendment (2026-12-22): a limit on waiting for fresh results

Deploy rule 1 says that when a deploy finishes, monitoring waits for fresh results before comparing them with the last email. It doesn't say how long. If something that reports on the system has stopped reporting, the wait never ends, and no emails are sent about that system.

**The wait ends 5 minutes after the deploy finishes, even if a source hasn't reported.** The next results to arrive are then compared with the last email, as normal. Checks from the missing source keep their last known result.

The limit also applies to the wait after a deploy of something the system depends on. A new deploy starts a new wait when it finishes.

For example, `lucos_repos` deploys while `lucos_schedule_tracker`, which reports on its scheduled jobs, is down. The deploy breaks its `database` check:

| | Email about `lucos_repos` |
|---|---|
| Without a limit | None until the tracker is back |
| With the limit | "1 failing check: database", about 5 minutes after the deploy finishes |

Every source normally reports about once a minute, so 5 minutes allows for several missed reports without holding a real failure back for long.

**The cost:** a missing source's last result could be out of date, so an email could occasionally list a check that has since recovered. That's better than silence.

lucas42 agreed to this on [#341](https://github.com/lucas42/lucos_monitoring/issues/341#issuecomment-7964904191), which also tracks implementing it.

## Amendment (2026-12-22): emails that fail to send

The Decision compares what's failing with what the last email said. It doesn't say what happens when that email couldn't be sent.

**An email only counts as the last one if it was sent.** What happens after a failure depends on whether the email could have arrived anyway:

- **It definitely wasn't sent**, because the mail server refused it or couldn't be reached. Monitoring still remembers the email before, and tries again until what the reader was last told is true.
- **It might have been sent**, because the connection dropped or the server didn't answer. Monitoring no longer knows what the reader was last told, so its next email says whatever is true by then, even if that's "Everything OK". This lasts until an email is sent successfully, even if later attempts definitely fail.

These rules apply to both:

- **Retries are 5 minutes apart for each system, and never stop** while there's something to say. Giving up would mean silence about a real failure.
- **Each retry says what's true at that point**, not what the failed email said.
- **An all-clear is treated the same as an alert.**
- **The deploy rules apply to retries too.** A failure whose alert wasn't sent, or might not have been, doesn't count as emailed about, so a deploy can hide it.
- **Only one email is being sent at a time for each system.** The next comparison waits for the result.
- **An attempt that takes more than 2 minutes has failed**, and so has one that ends in anything other than success. Unless it's clear that the email wasn't sent, it might have been. The mail library can otherwise wait 20 minutes for a server that connects but doesn't answer.
- **Loganne isn't affected by whether an email was sent.** It gets each event once, with no repeats for retries, so monitoring has to remember separately what it last told Loganne.

There's no queue of unsent emails. The next results to arrive after the 5 minutes trigger the retry.

When an email definitely wasn't sent:

| Situation | Email |
|---|---|
| An alert fails to send, and the system is still failing | The alert, within about 5 minutes of mail working again |
| An alert fails to send, and the system recovers before a retry succeeds | None: the reader never heard about the problem |
| An all-clear fails to send | "Everything OK", within about 5 minutes of mail working again |
| An all-clear fails to send, and the same checks fail again before a retry succeeds | None: the last email is true again |
| Several things change on a system while mail is down | One, if the last email is out of date when mail returns |

When an email might have been sent, there's always one more, saying what's true by then. Without that, a failure could go unreported:

| What happens on `lucos_photos` | Last email that arrived |
|---|---|
| `db-reachable` fails | "1 failing check: db-reachable" |
| It recovers. The all-clear arrives, but the connection drops before the mail server confirms it | "Everything OK" |
| It fails again before the retry | "Everything OK", which is now wrong |
| The retry is due | "1 failing check: db-reachable" |

If monitoring had still remembered the first email, it would have thought that was true again and sent nothing.

**The costs:**

- When an email might have been sent, the next one can repeat it, or say "Everything OK" about a problem the reader never heard of.
- A late email doesn't say that it's late. Loganne shows when the problem started.
- If monitoring restarts while mail is down, an unsent all-clear is lost. Anything still failing is alerted again, as after any restart.
- While mail is down, new failures only show on the dashboard and in Loganne. That's unchanged.

lucas42 agreed to this on [#344](https://github.com/lucas42/lucos_monitoring/issues/344#issuecomment-7968070188), and to the handling of emails that might have been sent [in a later comment](https://github.com/lucas42/lucos_monitoring/issues/344#issuecomment-7968562832). That issue also tracks implementing it, which depends on [#312](https://github.com/lucas42/lucos_monitoring/issues/312), which moves sending into its own process, where the result will be known.
