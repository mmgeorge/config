# Commit-message generation latency

Forge saves the provider and model selection, not the conversation. Each generated commit message opens a fresh provider session, then closes it before returning the message. A Git commit with a hand-written message does not start a provider request. See the [temporary generation lifecycle](../nvim/contributing/forge/architecture/commit-messages.md#temporary-generation).

## Measured baseline

The Copilot SDK trace immediately before commit `fb379fa7` (December 4, 2026, 5:23 PM Pacific) took **9.00 s** from SDK startup through shutdown. The trace timestamp aligns with the Git commit, but the trace does not record its hash. Cleanup took more than half of the measured time.

| Phase | Time (s) | Main cost |
| --- | ---: | --- |
| Provider setup | 1.75 | Two `models.list` calls took 811 ms and 817 ms. The two `sdk.start` calls took 43 ms combined, and `session.create` took 63 ms. |
| Model turn | ~2.21 | Inferred from the gap between the last setup call and first cleanup call. Includes provider overhead, not just inference. |
| Cleanup | 5.04 | `session.detach` took 5.02 s and reported success. |

The preceding trace took **9.04 s**, including **5.03 s** in `session.detach`. The local trace IDs are `generation-04142141-7e02-4b99-80ae-74c120e32b78` and `generation-cd193b5c-8c80-49c9-84e7-627b506e9050`, respectively. These measurements cover the provider lifecycle, not diff preparation or editor redraw.

## Where to investigate first

Find out why Copilot's `session.detach` takes about five seconds and whether that wait can be reduced without weakening cleanup on success, failure, or cancellation. Then check why setup fetches the model catalog twice. The measured SDK startup time alone does not justify keeping a provider session alive between requests.
