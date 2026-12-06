/- Separately granted name resolution and outbound TCP to exact numeric peers. -/
import Linen.Control.Monad.Effect
import Linen.Network.Socket.Blocking
import Std.Net.Addr

namespace Control.Monad.Effect.Network

open _root_.Network.Socket (AddrInfo SockAddr Family withSocket setNonBlocking)

/-- Hosts the resolver may look up. An empty allowlist denies all lookups. -/
abbrev ResolverPolicy := List String

/-- Allow an exact host independently of permission to open a connection. -/
def ResolverPolicy.allows (policy : ResolverPolicy) (host : String) : Bool :=
  !host.isEmpty && host.utf8ByteSize ≤ 253 &&
    host.all (fun c => c.toNat < 128 && (c.isAlphanum || c == '.' || c == '-')) &&
    policy.contains host

/-- Resolve names without giving a computation any socket capability. -/
inductive Resolve (policy : ResolverPolicy) : Type → Type where
  /-- Look up a host in the policy. -/
  | lookup (host : String) (allowed : policy.allows host = true) : Resolve policy (List AddrInfo)

/-- Resolve an independently approved host. -/
def lookup {effects : List (Type → Type)} (policy : ResolverPolicy)
    [Data.OpenUnion.Member (Resolve policy) effects] (host : String)
    (allowed : policy.allows host = true := by decide) : Eff effects (List AddrInfo) :=
  send (Resolve.lookup host allowed)

/-- Interpret the permitted lookups with a host-supplied resolver. -/
def runResolveWith {policy : ResolverPolicy} {α : Type} (resolve : String → IO (List AddrInfo)) :
    Eff [Resolve policy] α → IO α :=
  interpretM fun | .lookup host _ => resolve host

/-- Resolve approved hosts through the system resolver. -/
def runResolve {policy : ResolverPolicy} {α : Type} : Eff [Resolve policy] α → IO α :=
  runResolveWith (fun host => _root_.Network.Socket.getAddrInfo host "0")

/-- An exact TCP endpoint. A numeric address keeps resolution separate from
    the authority to connect. -/
structure Peer where
  /-- IPv4 or IPv6 destination. -/
  address : Std.Net.IPAddr
  /-- Destination port. -/
  port : UInt16
  deriving DecidableEq

/-- Open a connection to one peer with independent outbound and inbound byte
    budgets. Leave both at zero for a connection-only probe. -/
structure TcpRule where
  /-- The single endpoint covered by this rule. -/
  peer : Peer
  /-- Maximum bytes sent during one exchange. -/
  maxSendBytes : Nat := 0
  /-- Maximum bytes requested from one receive. -/
  maxReceiveBytes : Nat := 0

/-- Check the complete exchange against a single endpoint rule. A zero send
    or receive count requests no action in that direction. -/
def TcpRule.allows (rule : TcpRule) (peer : Peer) (sendBytes receiveBytes : Nat) : Bool :=
  decide (rule.peer = peer) && peer.port != 0 &&
    sendBytes ≤ rule.maxSendBytes && receiveBytes ≤ rule.maxReceiveBytes

/-- Outbound connections with bounded I/O and no exposed socket handle. -/
inductive TCP (rules : List TcpRule) : Type → Type where
  /-- Connect, optionally send bytes and receive one bounded chunk, then close. -/
  | exchange (peer : Peer) (data : ByteArray) (receiveBytes : Nat)
      (allowed : rules.any (fun rule => rule.allows peer data.size receiveBytes) = true) : TCP rules ByteArray

/-- Exchange bytes with one authorized TCP peer. Use an empty payload and
    zero receive count to test that the peer accepts a connection. -/
def exchange {effects : List (Type → Type)} (rules : List TcpRule)
    [Data.OpenUnion.Member (TCP rules) effects] (peer : Peer) (data : ByteArray) (receiveBytes : Nat)
    (allowed : rules.any (fun rule => rule.allows peer data.size receiveBytes) = true := by decide) :
    Eff effects ByteArray :=
  send (TCP.exchange peer data receiveBytes allowed)

/-- Interpret bounded exchanges through a transport selected by the host. -/
def runTCPWith {rules : List TcpRule} {α : Type}
    (transport : Peer → ByteArray → Nat → IO ByteArray) : Eff [TCP rules] α → IO α :=
  interpretM fun
    | .exchange peer data maxReceive _ => do
      let reply ← transport peer data maxReceive
      unless reply.size ≤ maxReceive do throw (IO.userError "TCP reply exceeded the requested size")
      return reply

private def connectOnce (peer : Peer) (data : ByteArray) (receiveBytes : Nat) : IO ByteArray := do
  let (family, host) := match peer.address with
    | .v4 address => (Family.inet, toString address)
    | .v6 address => (Family.inet6, toString address)
  let destination : SockAddr := ⟨host, peer.port⟩
  withSocket family .stream fun socket => do
    let socket ← _root_.Network.Socket.Blocking.connect socket destination
    setNonBlocking socket true
    unless data.isEmpty do _root_.Network.Socket.Blocking.sendAll socket data
    if receiveBytes == 0 then return ByteArray.empty
    _root_.Network.Socket.Blocking.recv socket receiveBytes

/-- Run admitted exchanges with the existing socket bracket and blocking
    adapter. Each request owns a fresh, scoped TCP connection. -/
def runTCP {rules : List TcpRule} {α : Type} : Eff [TCP rules] α → IO α :=
  runTCPWith connectOnce

end Control.Monad.Effect.Network
