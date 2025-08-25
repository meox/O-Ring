use "time"
use "collections"

interface tag Ringable
  """
  In order to avoid a match statement in the hot path of the Ring actor,
  we're going to define a "Ringable" interface which allows us to
  (temporarily) specify "Main" as a member.  It will never be called.
  """
  be ringring(t: U64, count: USize)


actor Main
  let env: Env

  var ring_size: USize = 0
  var number_loops: USize = 0
  var t0: U64 = 0
  var t1: U64 = 0
  var t2: U64 = 0

  new create(env': Env) =>
    env = env'
    try
      ring_size = env.args(1)?.usize()?
      number_loops = env.args(2)?.usize()?
      t0 = Time.millis()

      // We start our first Ring with a (temporary) next hop of Main.
      var fring: Ring = Ring(env.out, ring_size, number_loops, t0, this)
      var ring: Ring = fring

      // Spawn the remaining actors in the ring, passing the previously
      // spawned actor as an argument.
      for f in Range(1, ring_size) do
        ring = Ring(env.out, ring_size, number_loops, t0, ring)
      end
      t1 = Time.millis()

      // Update the first Ring Actor which currently has "Main" as the
      // next hop, to the last actor we spawned.
      fring.set_next(ring)

      // Initiate the message passing with a counter.
      ring.ringring(t1, (ring_size * number_loops))
    else
      env.out.print("Please run as: pony-o-ring N M")
    end

  be ringring(tx: U64, count: USize) => None
    // This will never execute.

  fun @runtime_override_defaults(rto: RuntimeOptions) =>
    // Due to the nature of this application:
    //   - Main exits immediately.
    //   - Only one actor is active at a time after that.
    //
    // We optimize the ponylang's scheduler for performance
    rto.ponymaxthreads = 2 // Maximum of two schedulers.
    rto.ponynoscale = true // Do not sleep idle schedulers.
    rto.ponynoyield = true // Do not let the scheduler yield the CPU.
    rto.ponynoblock = true // Do not run the cycle detector.

actor Ring
  var t0: U64
  var next: Ringable
  var ring_size: USize
  var number_loops: USize

  var out: OutStream tag

  new create(out': OutStream tag, ring_size': USize, number_loops': USize, t0': U64, next': Ringable) =>
    t0 = t0'
    next = next'
    ring_size = ring_size'
    number_loops = number_loops'
    out = out'

  be ringring(t1: U64, count: USize) => None
    if (count <= 1) then
      out.print((t1 - t0).string() + " " + (Time.millis() - t1).string() + " " + ring_size.string() + " " + number_loops.string())
    else
      next.ringring(t1, count - 1)
    end

  be set_next(next': Ring) =>
    next = next'



