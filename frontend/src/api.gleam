//// Typed client for the server API.

import gleam/dynamic/decode
import lustre/effect.{type Effect}
import rsvp

pub type Health {
  Health(status: String, version: String, db: String)
}

pub fn health_decoder() -> decode.Decoder(Health) {
  use status <- decode.field("status", decode.string)
  use version <- decode.field("version", decode.string)
  use db <- decode.field("db", decode.string)
  decode.success(Health(status:, version:, db:))
}

pub fn get_health(
  handler: fn(Result(Health, rsvp.Error(String))) -> msg,
) -> Effect(msg) {
  rsvp.get("/api/health", rsvp.expect_json(health_decoder(), handler))
}
