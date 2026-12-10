# Scoped worker processes

- **S1. Requests.** Run a line-validated request on an open worker with
  the requested timeout. The underlying worker reports protocol and IO
  failure and stops on a failed request.
- **S2. Ownership.** The runner stops and reaps the worker at scope exit.
  Explicit stop consumes the open state, ruling out subsequent calls.
- **S3. JSON-RPC.** `Worker.Rpc` encodes `call` requests with a numeric ID
  and positional JSON arguments. It returns a result only when the reply's
  numeric ID matches, and reports JSON-RPC errors or malformed replies as
  failures. It does not own the transport.
