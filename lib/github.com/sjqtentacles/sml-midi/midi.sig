(* midi.sig

   Standard MIDI File (SMF) reading and writing in pure Standard ML, for
   format 0 and format 1 files, plus a full channel-voice / meta event model
   and the canonical SMF variable-length quantity (VLQ) codec.

   Bytes are represented as `string` (each character is one byte, 0..255).
   Multi-byte integers are big-endian, as in the SMF specification.

   A track is a list of (delta-time, event) pairs, where the delta-time is the
   number of ticks since the previous event in the same track (the standard
   SMF representation). The number of ticks per quarter note is the file's
   `division`. Parsing transparently expands running status; writing always
   emits an explicit status byte (never running status), so a parse/write
   round-trip is structurally stable.

   No FFI, threads, clock or randomness: identical inputs always produce
   identical outputs (byte-for-byte) under MLton and Poly/ML. *)

signature MIDI =
sig
  exception Malformed of string

  (* ---- variable-length quantities (canonical SMF VLQ) ---- *)
  (* writeVLQ n: the canonical big-endian 7-bit encoding of n in
     0..0x0FFFFFFF (at most four bytes); raises Malformed otherwise. *)
  val writeVLQ : int -> string
  (* readVLQ s i: decode a VLQ starting at index i, returning the value and
     the index just past it, or NONE if the bytes are truncated or the
     quantity is longer than four bytes. *)
  val readVLQ  : string -> int -> (int * int) option

  (* ---- meta events ---- *)
  datatype meta =
      SequenceNumber of int
    | Text of string
    | Copyright of string
    | TrackName of string
    | InstrumentName of string
    | Lyric of string
    | Marker of string
    | CuePoint of string
    | ChannelPrefix of int
    | EndOfTrack
    | SetTempo of int                 (* microseconds per quarter note *)
    | SMPTEOffset of string           (* raw payload bytes *)
    | TimeSignature of { num : int, den : int, clocks : int, notes32 : int }
                                      (* den: a power of two up to 2^30; a
                                         larger one parses as UnknownMeta *)
    | KeySignature of { sf : int, minor : bool }   (* sf: -7..+7 *)
    | SequencerSpecific of string
    | UnknownMeta of int * string     (* type byte, raw payload; also a known
                                         fixed-length type whose payload is too
                                         short; surplus bytes are ignored *)

  (* ---- channel-voice / system events ---- *)
  datatype event =
      NoteOff        of { chan : int, note : int, vel : int }
    | NoteOn         of { chan : int, note : int, vel : int }
    | KeyPressure    of { chan : int, note : int, pressure : int }
    | ControlChange  of { chan : int, ctrl : int, value : int }
    | ProgramChange  of { chan : int, program : int }
    | ChannelPressure of { chan : int, pressure : int }
    | PitchBend      of { chan : int, value : int }   (* 0..16383, center 8192 *)
    | SysEx          of string        (* status F0; the bytes after the length *)
    | SysExEscape    of string        (* status F7: a sysex continuation packet
                                         or an escape for arbitrary bytes *)
    | Meta           of meta

  type track = (int * event) list     (* (delta-time in ticks, event) *)
  type smf = { format : int, division : int, tracks : track list }

  (* ---- read / write whole files ---- *)
  (* parse a complete SMF (MThd + MTrk chunks); raises Malformed on bad input,
     including truncated events or chunks and missing tracks. *)
  val parse : string -> smf
  (* serialize an SMF to bytes (MThd header + one MTrk per track);
     raises Malformed if a field is outside the range the file can store. *)
  val write : smf -> string

  (* ---- helpers ---- *)
  val toHex   : string -> string      (* space-separated uppercase hex bytes *)
  val ntracks : smf -> int

  (* ================================================================
     Everything below was added after the first release. None of it
     changes `parse`, `write`, `readVLQ`, `writeVLQ`, `toHex` or `ntracks`.

     Which exceptions the functions above raise:
       parse     Malformed only, on any byte string.
       write     Malformed for a field the file cannot store.
       writeVLQ  Malformed for a negative argument or one over 0x0FFFFFFF.
       readVLQ   none for a start index >= 0; a negative start index
                 raises Subscript.
     What `parse` tolerates without complaint: chunks whose id is not
     "MTrk" are skipped; bytes after the first EndOfTrack of a track and
     bytes after the last declared track are ignored; a header longer
     than 6 bytes is honoured; a track without EndOfTrack is returned as
     it is. `parseLenient` reports these (except unknown chunks and long
     headers, which the format allows). `format` is not interpreted, so a
     format 2 file passes through both ways.
     ================================================================ *)

  (* ---- parsing without exceptions ---- *)
  (* Offsets are byte indexes into the input.
     Truncated n: more bytes were needed at offset n, where the input or
       the enclosing chunk ends (also: input shorter than a header, or a
       chunk length larger than what is left).
     BadHeader msg: no "MThd", a header length under 6, or fewer MTrk
       chunks than the header declares.
     BadEvent (n, msg): the byte at offset n cannot start or continue an
       event. *)
  datatype error =
      Truncated of int
    | BadHeader of string
    | BadEvent of int * string
  datatype parsed = Ok of smf | Err of error

  (* parseResult s never raises. It returns Ok x exactly when parse s
     returns x, and Err _ exactly when parse s raises Malformed. *)
  val parseResult   : string -> parsed
  val errorToString : error -> string

  (* parseLenient s reads as much as it can and returns a warning for each
     repair, in file order. Repairs: a track without EndOfTrack gets one
     (delta 0); an event that is damaged or cut off ends its track there
     (the events before it are kept); a chunk length that runs past the end
     of the input is cut to the input; fewer tracks than declared are
     accepted; bytes after EndOfTrack inside a chunk and bytes after the
     last track are reported. As in `parse`, a running-status byte after a
     sysex or meta event counts as damage. Every returned track ends in EndOfTrack. An
     empty warning list means `parse` returns the same value. Raises
     Malformed only when the 14-byte header itself is unusable. *)
  val parseLenient : string -> smf * string list

  (* validate x lists, in order, everything that makes x not a well-formed
     file: every field `write` rejects (so validate x = [] implies write x
     does not raise, unless a sysex or meta payload is longer than
     0x0FFFFFFF bytes, which is not checked), plus format 0 without
     exactly one track, a format over 2, division 0 or a division that reads back differently, an SMPTE
     division with a frame rate other than 24, 25, 29, 30 or with 0 ticks
     per frame, a track that does not end in EndOfTrack, an EndOfTrack
     before the end of a track, tempo 0, a key signature outside -7..7, a
     channel prefix outside 0..15, a time-signature denominator that is
     not a power of two in 1..2^30, an SMPTE offset payload that is not 5
     bytes, an UnknownMeta whose type and payload `parse` reads as another
     event (UnknownMeta (0x01, "x") comes back as Text "x"; one of type
     0x2F is an EndOfTrack in the file, ends the track for a reader, and
     counts as one in the two EndOfTrack checks here). Tracks and events are numbered from 0. *)
  val validate : smf -> string list

  (* ---- Word8Vector entry points ---- *)
  val parseBytes : Word8Vector.vector -> smf          (* as parse *)
  val writeBytes : smf -> Word8Vector.vector          (* as write *)

  (* ---- printing ---- *)
  (* One line, the same text on every compiler. Text payloads are quoted,
     with `"` and `\` escaped and bytes outside 32..126 as \xHH; raw
     payloads are hex in brackets. Example:
     NoteOn {chan=0, note=60, vel=96}; Meta (TrackName "demo"). *)
  val eventToString : event -> string
  val metaToString  : meta -> string

  (* ---- running-status writer ---- *)
  (* As write, but a channel status byte equal to the previous one in the
     same track is left out. Any sysex or meta event cancels running
     status. parse (writeCompact x) = parse (write x), the result is never
     longer than write x, and it raises Malformed on the same inputs. *)
  val writeCompact : smf -> string

  (* ---- typed views of `division` and the SMPTE offset payload ---- *)
  (* The `division` int of an smf is the signed 16-bit header field.
     1..32767 is ticks per quarter note. A negative value is SMPTE time:
     with raw = division + 65536, the high byte is 256 - fps and the low
     byte is ticks per frame; bytes E2 50 read as -7600, which is
     SMPTE {fps = 30, ticksPerFrame = 80}. fps 29 means 30 drop-frame
     (29.97). *)
  datatype division =
      PPQ of int
    | SMPTE of { fps : int, ticksPerFrame : int }
  (* NONE for 0 and for anything outside -32768..32767. *)
  val divisionOf    : int -> division option
  (* Inverse of divisionOf. Raises Malformed unless PPQ is in 1..32767,
     fps in 1..128 and ticksPerFrame in 0..255. *)
  val divisionToInt : division -> int

  (* The five payload bytes of an SMPTEOffset meta: hour, minute, second,
     frame, hundredths of a frame. The bytes are not interpreted further
     (in MIDI Time Code the hour byte also carries the frame rate in bits
     5 and 6). NONE unless the payload is exactly 5 bytes. *)
  val smpteOffset : string
                    -> { hr : int, mn : int, se : int, fr : int, ff : int } option
  (* NONE unless every field is in 0..255. *)
  val smpteOffsetBytes : { hr : int, mn : int, se : int, fr : int, ff : int }
                         -> string option

  (* ---- absolute time ---- *)
  (* Ticks are counted from the start of the track. The functions in this
     section and the two below raise Malformed for a negative delta-time
     and for a tick above 2^31-1 (the same limit on every compiler), with
     two exceptions: filterChannel and concat do not compute ticks. They
     check only the delta-times they read, and the limit applies only to
     the sums they form when an event is dropped.
     A file stores a delta-time of at most 0x0FFFFFFF. Functions that drop,
     move or create events can return a longer one (a gap of 2^28 ticks or
     more), which `validate` reports and `write` rejects. *)
  (* toAbsolute: the same events with the tick of each in place of its
     delta-time. *)
  val toAbsolute   : track -> (int * event) list
  (* fromAbsolute: sort by tick (events with equal ticks keep their order)
     and turn ticks back into delta-times. Raises Malformed for a negative
     tick. fromAbsolute (toAbsolute t) = t. *)
  val fromAbsolute : (int * event) list -> track

  (* tempoMap x: every SetTempo of every track as (tick, microseconds per
     quarter note), strictly increasing in tick and always starting at
     tick 0. Without a SetTempo at tick 0 the first entry is (0, 500000),
     the format's default of 120 quarter notes a minute. Of several
     SetTempo events on one tick the last (later track, later event) wins.
     All tracks share one timeline here and in the conversions below,
     whatever the format. The tracks of a format 2 file are independent
     sequences: pass them one at a time, as {format = 0, division =
     division, tracks = [t]}. Tempo values are returned as they are, not
     checked. *)
  val tempoMap : smf -> (int * int) list

  (* Exact integer conversions; times are microseconds from the start,
     rounded down. With a PPQ division the tempo map is used; with an
     SMPTE division one tick is 1/(fps * ticksPerFrame) second (fps 29
     counts as 30000/1001) and tempo events are ignored. Both raise
     Malformed for a division that divisionOf rejects, an SMPTE division
     with 0 ticks per frame, a negative argument, or (PPQ only) a negative
     tempo in the tempo map. Apply to the smf once
     and reuse the result for many queries: `val f = tickToMicros x`
     builds the tempo table once and each `f t` is a binary search.
     microsToTick x us is the last tick that starts at or before us, so
     tickToMicros x (microsToTick x us) <= us and
     microsToTick x (tickToMicros x t) >= t. The result stops at 2^31-1. *)
  val tickToMicros : smf -> int -> IntInf.int
  val microsToTick : smf -> IntInf.int -> int

  (* The tick of the last event of the longest track (0 without events). *)
  val durationTicks  : smf -> int
  val durationMicros : smf -> IntInf.int

  (* ---- track operations ---- *)
  (* merge ts: all events of all tracks in tick order; on equal ticks the
     earlier track comes first and each track keeps its own order. Every
     EndOfTrack is dropped and one is put at the end, at the tick where
     the longest track ended. merge [] = [(0, Meta EndOfTrack)]. *)
  val merge : track list -> track
  (* One track holding the merge of all tracks, format 0. *)
  val toFormat0 : smf -> smf
  (* splitByChannel t: first a track with everything that is not a channel
     message (meta and sysex events; also channel messages whose channel
     is outside 0..15), then one track per channel that occurs, in rising
     channel order. Ticks are kept, and every track ends in an EndOfTrack
     at the tick where t ended. *)
  val splitByChannel : track -> track list
  (* A format 1 file is returned as it is. Anything else becomes format 1
     with tracks = splitByChannel (merge tracks). For format 2 this plays
     its independent sequences at the same time, all from tick 0; to keep
     them apart, convert each track as a file of its own. *)
  val toFormat1 : smf -> smf
  (* filterChannel c t: drop the channel messages of every channel but c.
     Meta and sysex events stay, and so does the tick of every event kept. *)
  val filterChannel : int -> track -> track
  (* concat a b: a without its EndOfTrack events, then b, with b starting
     at the tick where a ended. concat a [] = a. Only the first delta-time
     of b is looked at. *)
  val concat : track -> track -> track

  (* ---- notes ---- *)
  type note = { start : int, duration : int, chan : int, note : int, vel : int }
  (* notes t: each NoteOn with velocity over 0 is paired with the next
     NoteOff, or NoteOn with velocity 0 or less, on the same channel and
     key. When
     several notes on one key are sounding, the one that started first is
     closed first. A note still sounding at the end of the track is closed
     at the tick of the last event. The result is in the order of the
     NoteOn events. A NoteOff with nothing to close is ignored, and so are
     note events with a channel outside 0..15 or a key outside 0..127. *)
  val notes : track -> note list
  (* fromNotes ns: a track of NoteOn and NoteOff (velocity 0) events ending
     in EndOfTrack. Notes are taken in the order (start, duration, chan,
     note, vel). On one tick, the NoteOffs of notes that began earlier come
     first, then the NoteOns, then the NoteOffs of zero-length notes.
     Raises Malformed unless chan is in 0..15, note in 0..127, vel in
     1..127, start and duration are 0 or more and start + duration is at
     most 2^31-1. notes (fromNotes ns) is ns in that order, provided that
     on each channel and key no note starts before another and ends after
     it. *)
  val fromNotes : note list -> track
end
