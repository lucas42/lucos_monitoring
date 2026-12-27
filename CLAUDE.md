# lucos_monitoring

## Notification scenarios

`test/notification_scenarios_tests.erl` sets out what monitoring promises about emails: a real outage always ends in a notification, and monitoring stays quiet when it should.

**Changing or deleting one of those scenarios is a behaviour change, so lucas42 must approve it on an issue before implementation starts.**

- The issue says in plain words which behaviour changes and why.
- The PR links to that issue. lucas42 doesn't need to approve the PR.
- **Reviewers:** don't approve a PR which changes or deletes a scenario unless the linked issue shows his approval.
- If the need for a change only comes up during implementation, stop and take it to the issue first.

Adding a scenario doesn't need his approval.

## Checking that a test can fail

If you break the code on purpose to see a test fail, `rm -rf _build/test/lib/lucos_monitoring` before every run, including the one after restoring it. rebar3 can otherwise keep running the previous build.
