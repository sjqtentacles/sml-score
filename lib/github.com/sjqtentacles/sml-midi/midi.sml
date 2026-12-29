(* midi.sml - Standard MIDI File (SMF) codec in pure Standard ML.

   Bytes are `string`s, one character per byte (0..255). Integers in the file
   are big-endian. Writing always emits explicit status bytes; parsing expands
   running status. *)

structure Midi :> MIDI =
struct

  exception Malformed of string

  (* ---------------- byte helpers ---------------- *)
  fun byte n = String.str (Char.chr (n mod 256))
  fun u16 n = byte (n div 256) ^ byte n
  fun u24 n = byte (n div 65536) ^ byte (n div 256) ^ byte n
  fun u32 n = byte (n div 16777216) ^ byte (n div 65536) ^ byte (n div 256) ^ byte n

  fun ordAt (s, i) = Char.ord (String.sub (s, i))

  fun rdU16 (s, i) = ordAt (s, i) * 256 + ordAt (s, i + 1)
  fun rdU24 (s, i) = ordAt (s, i) * 65536 + ordAt (s, i + 1) * 256 + ordAt (s, i + 2)
  (* A 32-bit length, which must not exceed `avail`. The top byte is tested
     first because a value of 2^31 or more overflows a 32-bit int. *)
  fun rdLen (s, i, avail) =
    let
      val n =
        if ordAt (s, i) >= 0x80 then avail + 1
        else ordAt (s, i) * 16777216 + ordAt (s, i + 1) * 65536
             + ordAt (s, i + 2) * 256 + ordAt (s, i + 3)
    in
      if n > avail then raise Malformed "length exceeds the bytes remaining"
      else n
    end

  fun signedByte b = if b >= 128 then b - 256 else b
  fun byteOfSigned n = byte ((n + 256) mod 256)

  fun pow2 0 = 1 | pow2 n = 2 * pow2 (n - 1)
  fun ilog2 n = if n <= 1 then 0 else 1 + ilog2 (n div 2)

  fun toHex s =
    let
      val digits = "0123456789ABCDEF"
      fun hx c =
        let val n = Char.ord c
        in String.str (String.sub (digits, n div 16))
           ^ String.str (String.sub (digits, n mod 16))
        end
    in
      String.concatWith " " (List.map hx (String.explode s))
    end

  (* ---------------- VLQ ---------------- *)
  fun writeVLQ n =
    if n < 0 then raise Malformed "writeVLQ: negative"
    else if n > 0x0FFFFFFF then raise Malformed "writeVLQ: over four bytes"
    else
      let
        (* seven-bit groups, most significant first *)
        fun groups 0 = [0]
          | groups x =
              let fun go 0 = [] | go y = go (y div 128) @ [y mod 128]
              in go x end
        val gs = groups n
        val k = List.length gs
        fun emit (_, []) = ""
          | emit (i, g :: rest) =
              byte (if i < k - 1 then g + 128 else g) ^ emit (i + 1, rest)
      in
        emit (0, gs)
      end

  fun readVLQ s i =
    let
      fun go (i, acc, count) =
        if i >= String.size s orelse count >= 4 then NONE
        else
          let
            val b = ordAt (s, i)
            val acc' = acc * 128 + (b mod 128)
          in
            if b >= 128 then go (i + 1, acc', count + 1)
            else SOME (acc', i + 1)
          end
    in
      go (i, 0, 0)
    end

  (* ---------------- event model ---------------- *)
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
    | SetTempo of int
    | SMPTEOffset of string
    | TimeSignature of { num : int, den : int, clocks : int, notes32 : int }
    | KeySignature of { sf : int, minor : bool }
    | SequencerSpecific of string
    | UnknownMeta of int * string

  datatype event =
      NoteOff        of { chan : int, note : int, vel : int }
    | NoteOn         of { chan : int, note : int, vel : int }
    | KeyPressure    of { chan : int, note : int, pressure : int }
    | ControlChange  of { chan : int, ctrl : int, value : int }
    | ProgramChange  of { chan : int, program : int }
    | ChannelPressure of { chan : int, pressure : int }
    | PitchBend      of { chan : int, value : int }
    | SysEx          of string
    | SysExEscape    of string
    | Meta           of meta

  type track = (int * event) list
  type smf = { format : int, division : int, tracks : track list }

  fun ntracks ({ tracks, ... } : smf) = List.length tracks

  (* ---------------- write range checks ---------------- *)
  fun inRange what (lo, hi) n =
    if n < lo orelse n > hi then raise Malformed ("write: " ^ what ^ " out of range")
    else n

  fun data7 n = byte (inRange "data byte" (0, 127) n)
  fun byte8 what n = byte (inRange what (0, 255) n)
  fun status hi chan = byte (hi + inRange "channel" (0, 15) chan)

  (* The file stores log2 of the denominator. *)
  fun denLog2 den =
    let val e = ilog2 den
    in if den >= 1 andalso pow2 e = den then e
       else raise Malformed "write: time signature denominator not a power of two"
    end

  (* ---------------- meta encode ---------------- *)
  (* returns (typeByte, payload) *)
  fun encMeta m =
    case m of
        SequenceNumber n => (0x00, u16 (inRange "sequence number" (0, 65535) n))
      | Text s           => (0x01, s)
      | Copyright s      => (0x02, s)
      | TrackName s      => (0x03, s)
      | InstrumentName s => (0x04, s)
      | Lyric s          => (0x05, s)
      | Marker s         => (0x06, s)
      | CuePoint s       => (0x07, s)
      | ChannelPrefix n  => (0x20, byte8 "channel prefix" n)
      | EndOfTrack       => (0x2F, "")
      | SetTempo t       => (0x51, u24 (inRange "tempo" (0, 0xFFFFFF) t))
      | SMPTEOffset raw  => (0x54, raw)
      | TimeSignature { num, den, clocks, notes32 } =>
          (0x58, byte8 "time signature" num ^ byte (denLog2 den)
                 ^ byte8 "time signature" clocks ^ byte8 "time signature" notes32)
      | KeySignature { sf, minor } =>
          (0x59, byteOfSigned (inRange "key signature" (~128, 127) sf) ^ byte (if minor then 1 else 0))
      | SequencerSpecific raw => (0x7F, raw)
      | UnknownMeta (t, raw)  => (inRange "meta type" (0, 127) t, raw)

  (* ---------------- event encode ---------------- *)
  fun encEvent ev =
    case ev of
        NoteOff { chan, note, vel } => status 0x80 chan ^ data7 note ^ data7 vel
      | NoteOn { chan, note, vel }  => status 0x90 chan ^ data7 note ^ data7 vel
      | KeyPressure { chan, note, pressure } =>
          status 0xA0 chan ^ data7 note ^ data7 pressure
      | ControlChange { chan, ctrl, value } =>
          status 0xB0 chan ^ data7 ctrl ^ data7 value
      | ProgramChange { chan, program } => status 0xC0 chan ^ data7 program
      | ChannelPressure { chan, pressure } => status 0xD0 chan ^ data7 pressure
      | PitchBend { chan, value } =>
          let val v = inRange "pitch bend" (0, 16383) value
          in status 0xE0 chan ^ byte (v mod 128) ^ byte (v div 128) end
      | SysEx data => byte 0xF0 ^ writeVLQ (String.size data) ^ data
      | SysExEscape data => byte 0xF7 ^ writeVLQ (String.size data) ^ data
      | Meta m =>
          let val (t, payload) = encMeta m
          in byte 0xFF ^ byte t ^ writeVLQ (String.size payload) ^ payload end

  fun encTrack (tr : track) =
    let
      val body =
        String.concat
          (List.map (fn (delta, ev) => writeVLQ delta ^ encEvent ev) tr)
    in
      "MTrk" ^ u32 (String.size body) ^ body
    end

  fun write ({ format, division, tracks } : smf) =
    let
      val header =
        "MThd" ^ u32 6 ^ u16 (inRange "format" (0, 65535) format)
        ^ u16 (inRange "track count" (0, 65535) (List.length tracks))
        ^ u16 ((inRange "division" (~32768, 65535) division + 65536) mod 65536)
    in
      header ^ String.concat (List.map encTrack tracks)
    end

  (* ---------------- meta decode ---------------- *)
  (* A fixed-length meta that is too short stays raw, so that writing it back
     gives the same bytes. That includes the empty sequence number. In one that
     is too long the surplus is ignored, as SMF 1.0 asks. *)
  fun decMeta (t, data) =
    let
      val n = String.size data
      fun fixed (len, f) = if n >= len then f () else UnknownMeta (t, data)
    in
      case t of
          0x00 => fixed (2, fn () => SequenceNumber (rdU16 (data, 0)))
        | 0x01 => Text data
        | 0x02 => Copyright data
        | 0x03 => TrackName data
        | 0x04 => InstrumentName data
        | 0x05 => Lyric data
        | 0x06 => Marker data
        | 0x07 => CuePoint data
        | 0x20 => fixed (1, fn () => ChannelPrefix (ordAt (data, 0)))
        | 0x2F => EndOfTrack
        | 0x51 => fixed (3, fn () => SetTempo (rdU24 (data, 0)))
        | 0x54 => SMPTEOffset data
        | 0x58 =>
            (* a denominator over 2^30 does not fit every int; keep it raw *)
            if n >= 4 andalso ordAt (data, 1) <= 30 then
              TimeSignature { num = ordAt (data, 0), den = pow2 (ordAt (data, 1)),
                              clocks = ordAt (data, 2), notes32 = ordAt (data, 3) }
            else UnknownMeta (t, data)
        | 0x59 =>
            fixed (2, fn () =>
              KeySignature { sf = signedByte (ordAt (data, 0)),
                             minor = (ordAt (data, 1) = 1) })
        | 0x7F => SequencerSpecific data
        | _ => UnknownMeta (t, data)
    end

  (* ---------------- track parse (running status) ---------------- *)
  (* parse events in s[pos, endPos) ; `running` is the last channel status.
     endPos is at most size s, and no event may read past it. *)
  fun parseEvents (s, pos, endPos, running, acc) =
    if pos >= endPos then List.rev acc
    else
      let
        fun byteAt i =
          if i < endPos then ordAt (s, i) else raise Malformed "truncated event"
        fun vlqAt what i =
          case readVLQ s i of
              SOME (r as (_, next)) =>
                if next <= endPos then r else raise Malformed ("truncated " ^ what)
            | NONE => raise Malformed ("truncated " ^ what)
        fun payload (i, len) =
          if len <= endPos - i then String.substring (s, i, len)
          else raise Malformed "truncated event"
        val (delta, p1) = vlqAt "delta-time" pos
        val b0 = byteAt p1
        (* determine status byte and where data begins *)
        val (status, dataPos, running') =
          if b0 >= 0x80 then (b0, p1 + 1, if b0 < 0xF0 then SOME b0 else NONE)
          else
            (case running of
                 SOME r => (r, p1, SOME r)
               | NONE => raise Malformed "running status with no prior status")
        fun d i =
          let val b = byteAt (dataPos + i)
          in if b < 0x80 then b else raise Malformed "data byte >= 0x80" end
      in
        if status >= 0x80 andalso status <= 0xEF then
          let
            val chan = status mod 16
            val hi = status div 16
            val (ev, np) =
              case hi of
                  0x8 => (NoteOff { chan = chan, note = d 0, vel = d 1 }, dataPos + 2)
                | 0x9 => (NoteOn { chan = chan, note = d 0, vel = d 1 }, dataPos + 2)
                | 0xA => (KeyPressure { chan = chan, note = d 0, pressure = d 1 }, dataPos + 2)
                | 0xB => (ControlChange { chan = chan, ctrl = d 0, value = d 1 }, dataPos + 2)
                | 0xC => (ProgramChange { chan = chan, program = d 0 }, dataPos + 1)
                | 0xD => (ChannelPressure { chan = chan, pressure = d 0 }, dataPos + 1)
                | 0xE => (PitchBend { chan = chan, value = d 1 * 128 + d 0 }, dataPos + 2)
                | _ => raise Malformed "unreachable channel message"
          in
            parseEvents (s, np, endPos, running', (delta, ev) :: acc)
          end
        else if status = 0xF0 orelse status = 0xF7 then
          let
            val (len, lp) = vlqAt "sysex length" dataPos
            val data = payload (lp, len)
            val ev = if status = 0xF0 then SysEx data else SysExEscape data
          in
            parseEvents (s, lp + len, endPos, NONE, (delta, ev) :: acc)
          end
        else if status = 0xFF then
          let
            val mtype = byteAt dataPos
            val () = if mtype < 0x80 then ()
                     else raise Malformed "meta type >= 0x80"
            val (len, lp) = vlqAt "meta length" (dataPos + 1)
            val data = payload (lp, len)
            val ev = Meta (decMeta (mtype, data))
            val acc' = (delta, ev) :: acc
          in
            (* stop early on EndOfTrack, even if chunk padding follows *)
            case decMeta (mtype, data) of
                EndOfTrack => List.rev acc'
              | _ => parseEvents (s, lp + len, endPos, NONE, acc')
          end
        else raise Malformed ("unexpected status byte " ^ Int.toString status)
      end

  (* ---------------- file parse ---------------- *)
  fun parse s =
    let
      val total = String.size s
      val () = if total < 14 then raise Malformed "file too short" else ()
      val () = if String.substring (s, 0, 4) <> "MThd"
               then raise Malformed "missing MThd" else ()
      val hlen = rdLen (s, 4, total - 8)
      val () = if hlen < 6 then raise Malformed "header too short" else ()
      val format = rdU16 (s, 8)
      val nt = rdU16 (s, 10)
      val divRaw = rdU16 (s, 12)
      val division = if divRaw >= 32768 then divRaw - 65536 else divRaw
      (* header may declare a longer length than 6; skip extra bytes *)
      val firstChunk = 8 + hlen

      fun readChunks (pos, remaining, acc) =
        if remaining <= 0 then List.rev acc
        else if pos + 8 > total then raise Malformed "fewer tracks than declared"
        else
          let
            val id = String.substring (s, pos, 4)
            val bodyStart = pos + 8
            val len = rdLen (s, pos + 4, total - bodyStart)
            val bodyEnd = bodyStart + len
          in
            if id = "MTrk" then
              let val tr = parseEvents (s, bodyStart, bodyEnd, NONE, [])
              in readChunks (bodyEnd, remaining - 1, tr :: acc) end
            else
              (* skip unknown chunk without consuming a track slot *)
              readChunks (bodyEnd, remaining, acc)
          end

      val tracks = readChunks (firstChunk, nt, [])
    in
      { format = format, division = division, tracks = tracks }
    end
end
