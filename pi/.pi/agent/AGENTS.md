## Batch classification

When many items need the same judgment (e.g. triaging logs or ranking search results), proactively use Jev through Vercel AI Gateway in codemode: `models.classify({ provider: "vercel-ai-gateway", id: "typesafe-ai/jev" }, { state, questions })`. Filter with deterministic code first. Send only the minimum non-sensitive data needed. Review uncertain or failed classifications yourself, and return a summary with relevant examples rather than the full batch.
