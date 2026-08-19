type policy = Preserve | Persistent | Expires_at of Time.Instant.t
type ttl = Missing | Persistent | Expires_in of Time.Span.t
