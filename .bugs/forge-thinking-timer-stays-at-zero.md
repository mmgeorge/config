# Forge thinking timer stays at zero while waiting for a response

**Observed:** After sending a follow-up from a diff comment, the thinking-time indicator in the code block stayed at zero while the response was pending.

**Expected:** The displayed thinking time advances while the response is pending, even if no response text has appeared yet.

**Reproduction to try:** Send `Fix this.` from an existing diff comment thread and watch the thinking-time indicator before the assistant responds. It is not yet known whether ordinary chat prompts are affected.
