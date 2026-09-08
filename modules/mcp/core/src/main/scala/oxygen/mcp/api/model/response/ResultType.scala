package oxygen.mcp.api.model.response

import oxygen.predef.core.*

/**
  * The `resultType` every `2026-07-28` result MUST carry (schema: `"complete" | string`; an absent
  * field is treated as `"complete"` for backward compat). We only ever emit `complete` — the MRTR
  * `input_required` flow is out of scope for the supported surface.
  */
enum ResultType(final val value: String) derives StrictEnum {
  case Complete extends ResultType("complete")

  override final def toString: String = value
}
