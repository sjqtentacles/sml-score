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

  (* ================================================================
     Additions. Nothing above this line is changed by them, and none of
     the functions above calls anything below.
     Reference for the file format: Standard MIDI Files 1.0 (MIDI
     Manufacturers Association, RP-001).
     ================================================================ *)

  (* ---------------- small list helpers ---------------- *)
  (* map without recursion depth proportional to the list *)
  fun tmap f xs = List.rev (List.foldl (fn (x, acc) => f x :: acc) [] xs)

  (* Stable merge sort. The input is cut into rising runs first, so sorted
     input costs one pass and k sorted lists laid end to end cost
     O(n log k). Every loop is tail recursive. *)
  fun sortBy (le : 'a * 'a -> bool) (xs : 'a list) : 'a list =
    let
      fun mergeTwo ([], ys, acc) = List.revAppend (acc, ys)
        | mergeTwo (xs, [], acc) = List.revAppend (acc, xs)
        | mergeTwo (xs as x :: xt, ys as y :: yt, acc) =
            if le (x, y) then mergeTwo (xt, ys, x :: acc)
            else mergeTwo (xs, yt, y :: acc)
      fun pass ([], acc) = List.rev acc
        | pass ([a], acc) = List.rev (a :: acc)
        | pass (a :: b :: rest, acc) = pass (rest, mergeTwo (a, b, []) :: acc)
      fun loop [] = []
        | loop [a] = a
        | loop runs = loop (pass (runs, []))
      fun runs (_, [], cur, acc) = List.rev (List.rev cur :: acc)
        | runs (last, y :: ys, cur, acc) =
            if le (last, y) then runs (y, ys, y :: cur, acc)
            else runs (y, ys, [y], List.rev cur :: acc)
    in
      case xs of
          [] => []
        | x :: rest => loop (runs (x, rest, [x], []))
    end

  (* ---------------- Word8Vector entry points ---------------- *)
  fun parseBytes v = parse (Byte.bytesToString v)
  fun writeBytes x = Byte.stringToBytes (write x)

  (* ---------------- printing ---------------- *)
  local
    val digits = "0123456789ABCDEF"
    fun hex2 n = String.str (String.sub (digits, n div 16))
                 ^ String.str (String.sub (digits, n mod 16))
    fun escChar c =
      let val n = Char.ord c
      in
        if c = #"\"" then "\\\""
        else if c = #"\\" then "\\\\"
        else if n >= 32 andalso n <= 126 then String.str c
        else "\\x" ^ hex2 n
      end
    fun quote s = "\"" ^ String.translate escChar s ^ "\""
    fun raw s = "[" ^ toHex s ^ "]"
    val i = Int.toString
  in
    fun metaToString m =
      case m of
          SequenceNumber n => "SequenceNumber " ^ i n
        | Text s           => "Text " ^ quote s
        | Copyright s      => "Copyright " ^ quote s
        | TrackName s      => "TrackName " ^ quote s
        | InstrumentName s => "InstrumentName " ^ quote s
        | Lyric s          => "Lyric " ^ quote s
        | Marker s         => "Marker " ^ quote s
        | CuePoint s       => "CuePoint " ^ quote s
        | ChannelPrefix n  => "ChannelPrefix " ^ i n
        | EndOfTrack       => "EndOfTrack"
        | SetTempo t       => "SetTempo " ^ i t
        | SMPTEOffset s    => "SMPTEOffset " ^ raw s
        | TimeSignature { num, den, clocks, notes32 } =>
            "TimeSignature {num=" ^ i num ^ ", den=" ^ i den ^ ", clocks="
            ^ i clocks ^ ", notes32=" ^ i notes32 ^ "}"
        | KeySignature { sf, minor } =>
            "KeySignature {sf=" ^ i sf ^ ", minor=" ^ Bool.toString minor ^ "}"
        | SequencerSpecific s => "SequencerSpecific " ^ raw s
        | UnknownMeta (t, s)  => "UnknownMeta (" ^ i t ^ ", " ^ raw s ^ ")"

    fun eventToString ev =
      case ev of
          NoteOff { chan, note, vel } =>
            "NoteOff {chan=" ^ i chan ^ ", note=" ^ i note ^ ", vel=" ^ i vel ^ "}"
        | NoteOn { chan, note, vel } =>
            "NoteOn {chan=" ^ i chan ^ ", note=" ^ i note ^ ", vel=" ^ i vel ^ "}"
        | KeyPressure { chan, note, pressure } =>
            "KeyPressure {chan=" ^ i chan ^ ", note=" ^ i note ^ ", pressure="
            ^ i pressure ^ "}"
        | ControlChange { chan, ctrl, value } =>
            "ControlChange {chan=" ^ i chan ^ ", ctrl=" ^ i ctrl ^ ", value="
            ^ i value ^ "}"
        | ProgramChange { chan, program } =>
            "ProgramChange {chan=" ^ i chan ^ ", program=" ^ i program ^ "}"
        | ChannelPressure { chan, pressure } =>
            "ChannelPressure {chan=" ^ i chan ^ ", pressure=" ^ i pressure ^ "}"
        | PitchBend { chan, value } =>
            "PitchBend {chan=" ^ i chan ^ ", value=" ^ i value ^ "}"
        | SysEx s       => "SysEx " ^ raw s
        | SysExEscape s => "SysExEscape " ^ raw s
        | Meta m        => "Meta (" ^ metaToString m ^ ")"
  end

  (* ---------------- parsing with offsets ---------------- *)
  (* A second reader, separate from `parse` so that `parse` stays as it
     was. It accepts and rejects exactly the same inputs in strict mode
     (the tests compare the two), and adds byte offsets and a lenient
     mode. *)
  datatype error =
      Truncated of int
    | BadHeader of string
    | BadEvent of int * string
  datatype parsed = Ok of smf | Err of error

  fun errorToString e =
    case e of
        Truncated n => "truncated at byte " ^ Int.toString n
      | BadHeader m => "bad header: " ^ m
      | BadEvent (n, m) => "bad event at byte " ^ Int.toString n ^ ": " ^ m

  exception Stop of error      (* internal; never leaves this structure *)

  (* a VLQ that must end before endPos (endPos <= size s) *)
  fun vlqIn (s, start, endPos) =
    let
      fun go (j, acc, count) =
        if count >= 4 then
          raise Stop (BadEvent (start, "variable-length quantity over four bytes"))
        else if j >= endPos then raise Stop (Truncated endPos)
        else
          let
            val b = ordAt (s, j)
            val acc' = acc * 128 + b mod 128
          in
            if b >= 128 then go (j + 1, acc', count + 1) else (acc', j + 1)
          end
    in
      go (start, 0, 0)
    end

  datatype step =
      Ev of int * event * int * int option   (* delta, event, next, running *)
    | StepErr of error

  (* one event starting at pos, inside s[pos, endPos) *)
  fun stepEvent (s, pos, endPos, running) =
    (let
       fun byteAt i =
         if i < endPos then ordAt (s, i) else raise Stop (Truncated endPos)
       fun payload (i, len) =
         if len <= endPos - i then String.substring (s, i, len)
         else raise Stop (Truncated endPos)
       val (delta, p1) = vlqIn (s, pos, endPos)
       val b0 = byteAt p1
       val (status, dataPos, running') =
         if b0 >= 0x80 then (b0, p1 + 1, if b0 < 0xF0 then SOME b0 else NONE)
         else
           (case running of
                SOME r => (r, p1, SOME r)
              | NONE =>
                  raise Stop (BadEvent (p1, "running status with no prior status")))
       fun d i =
         let val b = byteAt (dataPos + i)
         in if b < 0x80 then b
            else raise Stop (BadEvent (dataPos + i, "data byte >= 0x80"))
         end
     in
       if status <= 0xEF then
         let
           val chan = status mod 16
           val (ev, np) =
             case status div 16 of
                 0x8 => (NoteOff { chan = chan, note = d 0, vel = d 1 }, dataPos + 2)
               | 0x9 => (NoteOn { chan = chan, note = d 0, vel = d 1 }, dataPos + 2)
               | 0xA => (KeyPressure { chan = chan, note = d 0, pressure = d 1 }, dataPos + 2)
               | 0xB => (ControlChange { chan = chan, ctrl = d 0, value = d 1 }, dataPos + 2)
               | 0xC => (ProgramChange { chan = chan, program = d 0 }, dataPos + 1)
               | 0xD => (ChannelPressure { chan = chan, pressure = d 0 }, dataPos + 1)
               | _ =>
                   let val lo = d 0 val hi = d 1
                   in (PitchBend { chan = chan, value = hi * 128 + lo }, dataPos + 2) end
         in
           Ev (delta, ev, np, running')
         end
       else if status = 0xF0 orelse status = 0xF7 then
         let
           val (len, lp) = vlqIn (s, dataPos, endPos)
           val data = payload (lp, len)
         in
           Ev (delta, if status = 0xF0 then SysEx data else SysExEscape data,
               lp + len, NONE)
         end
       else if status = 0xFF then
         let
           val mtype = byteAt dataPos
           val () = if mtype < 0x80 then ()
                    else raise Stop (BadEvent (dataPos, "meta type >= 0x80"))
           val (len, lp) = vlqIn (s, dataPos + 1, endPos)
           val data = payload (lp, len)
         in
           Ev (delta, Meta (decMeta (mtype, data)), lp + len, NONE)
         end
       else
         raise Stop (BadEvent (p1, "unexpected status byte " ^ Int.toString status))
     end)
    handle Stop e => StepErr e

  (* events of s[pos, endPos): (events in reverse, whether EndOfTrack was
     seen, index after the last whole event, first error) *)
  fun scanTrack (s, pos, endPos, running, acc) =
    if pos >= endPos then (acc, false, pos, NONE)
    else
      case stepEvent (s, pos, endPos, running) of
          StepErr e => (acc, false, pos, SOME e)
        | Ev (delta, ev, np, running') =>
            (case ev of
                 Meta EndOfTrack => ((delta, ev) :: acc, true, np, NONE)
               | _ => scanTrack (s, np, endPos, running', (delta, ev) :: acc))

  (* a 32-bit big-endian length; NONE when it is 2^31 or more *)
  fun len32 (s, i) =
    if ordAt (s, i) >= 0x80 then NONE
    else SOME (ordAt (s, i) * 16777216 + ordAt (s, i + 1) * 65536
               + ordAt (s, i + 2) * 256 + ordAt (s, i + 3))

  (* raises Stop; in lenient mode only for an unusable header *)
  fun scanFile (lenient, s) : smf * string list =
    let
      val total = String.size s
      val () = if total < 14 then raise Stop (Truncated total) else ()
      val () = if String.substring (s, 0, 4) <> "MThd"
               then raise Stop (BadHeader "missing MThd") else ()
      val hlen =
        case len32 (s, 4) of
            NONE => raise Stop (Truncated total)
          | SOME n => if n > total - 8 then raise Stop (Truncated total) else n
      val () = if hlen < 6 then raise Stop (BadHeader "header too short") else ()
      val format = rdU16 (s, 8)
      val nt = rdU16 (s, 10)
      val divRaw = rdU16 (s, 12)
      val division = if divRaw >= 32768 then divRaw - 65536 else divRaw
      val i = Int.toString

      fun chunks (pos, remaining, idx, acc, warns) =
        if remaining <= 0 then
          (List.rev acc,
           if lenient andalso pos < total
           then (i (total - pos) ^ " bytes after the last track ignored") :: warns
           else warns)
        else if pos + 8 > total then
          if lenient then
            let
              val w1 = "header declares " ^ i nt ^ " tracks, found " ^ i idx
              val warns' =
                if pos < total
                then (i (total - pos) ^ " bytes after the last track ignored") :: w1 :: warns
                else w1 :: warns
            in (List.rev acc, warns') end
          else raise Stop (BadHeader "fewer tracks than declared")
        else
          let
            val id = String.substring (s, pos, 4)
            val bodyStart = pos + 8
            val avail = total - bodyStart
            val fits = case len32 (s, pos + 4) of
                           SOME n => if n <= avail then SOME n else NONE
                         | NONE => NONE
            val (len, warns) =
              case fits of
                  SOME n => (n, warns)
                | NONE =>
                    if lenient then
                      (avail, ("chunk at byte " ^ i pos
                               ^ ": length runs past the end of the input, cut to "
                               ^ i avail ^ " bytes") :: warns)
                    else raise Stop (Truncated total)
            val bodyEnd = bodyStart + len
          in
            if id = "MTrk" then
              let
                val (racc, eot, stop, err) = scanTrack (s, bodyStart, bodyEnd, NONE, [])
              in
                if lenient then
                  let
                    val t = "track " ^ i idx ^ ": "
                    val warns' =
                      case err of
                          SOME e =>
                            (t ^ errorToString e
                             ^ "; events from byte " ^ i stop
                             ^ " dropped, EndOfTrack added") :: warns
                        | NONE =>
                            if not eot then (t ^ "no EndOfTrack, one was added") :: warns
                            else if stop < bodyEnd then
                              (t ^ i (bodyEnd - stop) ^ " bytes after EndOfTrack ignored")
                              :: warns
                            else warns
                    val tr = List.rev (if eot then racc
                                       else (0, Meta EndOfTrack) :: racc)
                  in
                    chunks (bodyEnd, remaining - 1, idx + 1, tr :: acc, warns')
                  end
                else
                  (case err of
                       SOME e => raise Stop e
                     | NONE =>
                         chunks (bodyEnd, remaining - 1, idx + 1,
                                 List.rev racc :: acc, warns))
              end
            else chunks (bodyEnd, remaining, idx, acc, warns)
          end

      val (tracks, warns) = chunks (8 + hlen, nt, 0, [], [])
    in
      ({ format = format, division = division, tracks = tracks }, List.rev warns)
    end

  fun parseResult s = Ok (#1 (scanFile (false, s))) handle Stop e => Err e

  fun parseLenient s =
    scanFile (true, s) handle Stop e => raise Malformed (errorToString e)

  (* ---------------- division and SMPTE offset ---------------- *)
  datatype division =
      PPQ of int
    | SMPTE of { fps : int, ticksPerFrame : int }

  fun divisionOf d =
    if d >= 1 andalso d <= 32767 then SOME (PPQ d)
    else if d < 0 andalso d >= ~32768 then
      let val raw = d + 65536
      in SOME (SMPTE { fps = 256 - raw div 256, ticksPerFrame = raw mod 256 }) end
    else NONE

  fun divisionToInt (PPQ n) =
        if n >= 1 andalso n <= 32767 then n
        else raise Malformed "divisionToInt: ticks per quarter note outside 1..32767"
    | divisionToInt (SMPTE { fps, ticksPerFrame }) =
        if fps < 1 orelse fps > 128 then
          raise Malformed "divisionToInt: frames per second outside 1..128"
        else if ticksPerFrame < 0 orelse ticksPerFrame > 255 then
          raise Malformed "divisionToInt: ticks per frame outside 0..255"
        else ticksPerFrame - fps * 256

  fun smpteOffset s =
    if String.size s <> 5 then NONE
    else SOME { hr = ordAt (s, 0), mn = ordAt (s, 1), se = ordAt (s, 2),
                fr = ordAt (s, 3), ff = ordAt (s, 4) }

  fun smpteOffsetBytes { hr, mn, se, fr, ff } =
    let fun ok n = n >= 0 andalso n <= 255
    in
      if ok hr andalso ok mn andalso ok se andalso ok fr andalso ok ff
      then SOME (byte hr ^ byte mn ^ byte se ^ byte fr ^ byte ff)
      else NONE
    end

  (* ---------------- validate ---------------- *)
  fun validate ({ format, division, tracks } : smf) : string list =
    let
      val i = Int.toString
      val nt = List.length tracks
      fun out (lo, hi) n = n < lo orelse n > hi
      fun isPow2 n =
        n >= 1 andalso n <= 0x40000000 andalso pow2 (ilog2 n) = n

      val w = []
      val w =
        if out (0, 65535) format then ("format " ^ i format ^ " outside 0..65535") :: w
        else if format > 2 then ("format " ^ i format ^ " is not 0, 1 or 2") :: w
        else w
      val w =
        if format = 0 andalso nt <> 1
        then ("format 0 file has " ^ i nt ^ " tracks, expected 1") :: w
        else w
      val w = if nt > 65535 then (i nt ^ " tracks, at most 65535 fit") :: w else w
      val w =
        if division = 0 then "division is 0" :: w
        else if out (~32768, 65535) division
        then ("division " ^ i division ^ " outside ~32768..65535") :: w
        else if division >= 32768
        then ("division " ^ i division ^ " reads back as " ^ i (division - 65536)) :: w
        else
          case divisionOf division of
              SOME (SMPTE { fps, ticksPerFrame }) =>
                let
                  val w =
                    if fps = 24 orelse fps = 25 orelse fps = 29 orelse fps = 30 then w
                    else ("SMPTE division with " ^ i fps
                          ^ " frames per second, expected 24, 25, 29 or 30") :: w
                in
                  if ticksPerFrame = 0
                  then "SMPTE division with 0 ticks per frame" :: w else w
                end
            | _ => w

      (* faults of one event, newest first, each prefixed with `at` *)
      fun evFaults (at, ev, w) =
        let
          fun rng (what, lo, hi, n, w) =
            if out (lo, hi) n
            then (at ^ what ^ " " ^ i n ^ " outside " ^ i lo ^ ".." ^ i hi) :: w
            else w
          fun ch (c, w) = rng ("channel", 0, 15, c, w)
          fun d7 (what, n, w) = rng (what, 0, 127, n, w)
        in
          case ev of
              NoteOff { chan, note, vel } =>
                d7 ("velocity", vel, d7 ("note", note, ch (chan, w)))
            | NoteOn { chan, note, vel } =>
                d7 ("velocity", vel, d7 ("note", note, ch (chan, w)))
            | KeyPressure { chan, note, pressure } =>
                d7 ("pressure", pressure, d7 ("note", note, ch (chan, w)))
            | ControlChange { chan, ctrl, value } =>
                d7 ("value", value, d7 ("controller", ctrl, ch (chan, w)))
            | ProgramChange { chan, program } => d7 ("program", program, ch (chan, w))
            | ChannelPressure { chan, pressure } =>
                d7 ("pressure", pressure, ch (chan, w))
            | PitchBend { chan, value } =>
                rng ("pitch bend", 0, 16383, value, ch (chan, w))
            | SysEx _ => w
            | SysExEscape _ => w
            | Meta m =>
                (case m of
                     SequenceNumber n => rng ("sequence number", 0, 65535, n, w)
                   | ChannelPrefix n => rng ("channel prefix", 0, 15, n, w)
                   | SetTempo t =>
                       if t = 0 then (at ^ "tempo 0") :: w
                       else rng ("tempo", 0, 0xFFFFFF, t, w)
                   | SMPTEOffset s =>
                       if String.size s = 5 then w
                       else (at ^ "SMPTE offset payload of " ^ i (String.size s)
                             ^ " bytes, expected 5") :: w
                   | TimeSignature { num, den, clocks, notes32 } =>
                       let
                         val w = rng ("time signature numerator", 0, 255, num, w)
                         val w =
                           if isPow2 den then w
                           else (at ^ "time signature denominator " ^ i den
                                 ^ " is not a power of two in 1..2^30") :: w
                         val w = rng ("time signature clocks", 0, 255, clocks, w)
                       in
                         rng ("time signature notes32", 0, 255, notes32, w)
                       end
                   | KeySignature { sf, ... } => rng ("key signature", ~7, 7, sf, w)
                   | UnknownMeta (t, s) =>
                       (case decMeta (t, s) of
                            UnknownMeta _ => rng ("meta type", 0, 127, t, w)
                          | _ => (at ^ "UnknownMeta of type " ^ i t
                                  ^ " reads back as a different event") :: w)
                   | _ => w)
        end

      (* an UnknownMeta of type 2F is written as an EndOfTrack *)
      fun isEot (Meta EndOfTrack) = true
        | isEot (Meta (UnknownMeta (0x2F, _))) = true
        | isEot _ = false

      fun track (ti, tr, w) =
        let
          val tp = "track " ^ i ti
          (* lastEot: whether the event just seen was an EndOfTrack *)
          fun go ([], _, lastEot, w) =
                if lastEot then w else (tp ^ ": does not end with EndOfTrack") :: w
            | go ((delta, ev) :: rest, ei, _, w) =
                let
                  val at = tp ^ ", event " ^ i ei ^ ": "
                  val w =
                    if out (0, 0x0FFFFFFF) delta
                    then (at ^ "delta-time " ^ i delta ^ " outside 0..268435455") :: w
                    else w
                  val w = evFaults (at, ev, w)
                  val eot = isEot ev
                  val w =
                    if eot andalso not (List.null rest)
                    then (at ^ "EndOfTrack before the end of the track") :: w
                    else w
                in
                  go (rest, ei + 1, eot, w)
                end
        in
          go (tr, 0, false, w)
        end

      fun all ([], _, w) = w
        | all (tr :: rest, ti, w) = all (rest, ti + 1, track (ti, tr, w))
    in
      List.rev (all (tracks, 0, w))
    end

  (* ---------------- running-status writer ---------------- *)
  fun encTrackCompact (tr : track) =
    let
      (* encEvent always starts with the status byte *)
      fun go ([], _, acc) = String.concat (List.rev acc)
        | go ((delta, ev) :: rest, running, acc) =
            let
              val dl = writeVLQ delta
              val e = encEvent ev
              val st = String.sub (e, 0)
            in
              if Char.ord st >= 0xF0 then go (rest, NONE, e :: dl :: acc)
              else if running = SOME st
              then go (rest, running, String.extract (e, 1, NONE) :: dl :: acc)
              else go (rest, SOME st, e :: dl :: acc)
            end
      val body = go (tr, NONE, [])
    in
      "MTrk" ^ u32 (String.size body) ^ body
    end

  fun writeCompact ({ format, division, tracks } : smf) =
    let
      val header =
        "MThd" ^ u32 6 ^ u16 (inRange "format" (0, 65535) format)
        ^ u16 (inRange "track count" (0, 65535) (List.length tracks))
        ^ u16 ((inRange "division" (~32768, 65535) division + 65536) mod 65536)
    in
      String.concat (header :: tmap encTrackCompact tracks)
    end

  (* ---------------- absolute time ---------------- *)
  val maxTick = 0x7FFFFFFF

  (* a + d, for a in 0..maxTick; written so that nothing overflows even
     where int is 32 bits *)
  fun addTick (a, d) =
    if d < 0 then raise Malformed "negative delta-time"
    else if a > maxTick - d then raise Malformed "tick above 2^31-1"
    else a + d

  fun toAbsolute (tr : track) =
    let
      fun go ([], _, acc) = List.rev acc
        | go ((d, ev) :: rest, tick, acc) =
            let val t = addTick (tick, d) in go (rest, t, (t, ev) :: acc) end
    in
      go (tr, 0, [])
    end

  (* the tick of the last event *)
  fun trackEnd (tr : track) =
    List.foldl (fn ((d, _), tick) => addTick (tick, d)) 0 tr

  fun tickLe ((a, _) : int * 'a, (b, _) : int * 'a) = a <= b

  (* ticks already in rising order -> delta-times *)
  fun toDeltas (xs : (int * event) list) : track =
    let
      fun go ([], _, acc) = List.rev acc
        | go ((t, ev) :: rest, prev, acc) = go (rest, t, (t - prev, ev) :: acc)
    in
      go (xs, 0, [])
    end

  fun fromAbsolute xs =
    let
      val () =
        List.app (fn (t, _) =>
                    if t < 0 then raise Malformed "negative tick"
                    else if t > maxTick then raise Malformed "tick above 2^31-1"
                    else ())
                 xs
    in
      toDeltas (sortBy tickLe xs)
    end

  fun tempoMap ({ tracks, ... } : smf) : (int * int) list =
    let
      fun ofTrack (tr, acc0) =
        let
          fun go ([], _, acc) = acc
            | go ((d, ev) :: rest, tick, acc) =
                let val t = addTick (tick, d)
                in
                  case ev of
                      Meta (SetTempo us) => go (rest, t, (t, us) :: acc)
                    | _ => go (rest, t, acc)
                end
        in
          go (tr, 0, acc0)
        end
      (* all tracks in order, newest first, then back to file order *)
      val raw = List.rev (List.foldl ofTrack [] tracks)
      val sorted = sortBy tickLe raw
      (* of several entries on one tick keep the last *)
      fun dedupe ([], acc) = List.rev acc
        | dedupe ([x], acc) = List.rev (x :: acc)
        | dedupe ((x as (t1, _)) :: (rest as ((t2, _) :: _)), acc) =
            if t1 = t2 then dedupe (rest, acc) else dedupe (rest, x :: acc)
      val m = dedupe (sorted, [])
    in
      case m of
          (0, _) :: _ => m
        | _ => (0, 500000) :: m
    end

  (* Time conversion table. Segment k starts at tick ticks[k], where the
     elapsed time is cum[k] / den microseconds, and each of its ticks
     lasts rate[k] / den microseconds. *)
  datatype conv =
      NoConv of string
    | Conv of { den : IntInf.int, ticks : int vector,
                rate : IntInf.int vector, cum : IntInf.int vector }

  fun mkConv (x : smf) : conv =
    (case divisionOf (#division x) of
         NONE => NoConv "division is not a valid time base"
       | SOME (SMPTE { fps, ticksPerFrame }) =>
           if ticksPerFrame = 0 then NoConv "SMPTE division with 0 ticks per frame"
           else
             let
               (* 29 stands for 30000/1001 frames a second *)
               val (num, den) =
                 if fps = 29 then (100100, 3 * ticksPerFrame)
                 else (1000000, fps * ticksPerFrame)
             in
               Conv { den = IntInf.fromInt den, ticks = Vector.fromList [0],
                      rate = Vector.fromList [IntInf.fromInt num],
                      cum = Vector.fromList [IntInf.fromInt 0] }
             end
       | SOME (PPQ d) =>
           let
             val m = tempoMap x
             fun cums ([], _, _, _, acc) = List.rev acc
               | cums ((t, us) :: rest, prevT, prevUs, c, acc) =
                   let
                     val c' = c + IntInf.fromInt (t - prevT) * IntInf.fromInt prevUs
                   in
                     cums (rest, t, us, c', c' :: acc)
                   end
             val () = if List.exists (fn (_, us) => us < 0) m
                      then raise Malformed "negative tempo" else ()
           in
             Conv { den = IntInf.fromInt d,
                    ticks = Vector.fromList (tmap #1 m),
                    rate = Vector.fromList (tmap (fn (_, us) => IntInf.fromInt us) m),
                    cum = Vector.fromList (cums (m, 0, 0, IntInf.fromInt 0, [])) }
           end)
    handle Malformed m => NoConv m

  (* the last index k in 0..n-1 with ok k, given ok 0 and ok monotone *)
  fun lastWhere (n, ok) =
    let
      fun go (lo, hi) =          (* ok lo holds; answer is in lo..hi *)
        if lo >= hi then lo
        else
          let val mid = lo + (hi - lo + 1) div 2
          in if ok mid then go (mid, hi) else go (lo, mid - 1) end
    in
      go (0, n - 1)
    end

  fun tickToMicros x =
    case mkConv x of
        NoConv m => (fn _ => raise Malformed m)
      | Conv { den, ticks, rate, cum } =>
          (fn t =>
             if t < 0 then raise Malformed "negative tick"
             else
               let
                 val k = lastWhere (Vector.length ticks,
                                    fn j => Vector.sub (ticks, j) <= t)
                 val part = IntInf.fromInt (t - Vector.sub (ticks, k))
                            * Vector.sub (rate, k)
               in
                 IntInf.div (Vector.sub (cum, k) + part, den)
               end)

  fun microsToTick x =
    case mkConv x of
        NoConv m => (fn _ => raise Malformed m)
      | Conv { den, ticks, rate, cum } =>
          (fn (us : IntInf.int) =>
             if us < 0 then raise Malformed "negative time"
             else
               let
                 (* tick t is at or before us when its numerator is <= bound *)
                 val bound = us * den + den - 1
                 val k = lastWhere (Vector.length cum,
                                    fn j => Vector.sub (cum, j) <= bound)
                 val r = Vector.sub (rate, k)
                 val big = IntInf.fromInt maxTick
               in
                 if r <= 0 then maxTick
                 else
                   let
                     val t = IntInf.fromInt (Vector.sub (ticks, k))
                             + IntInf.div (bound - Vector.sub (cum, k), r)
                   in
                     if t >= big then maxTick else IntInf.toInt t
                   end
               end)

  fun durationTicks ({ tracks, ... } : smf) =
    List.foldl (fn (tr, m) => Int.max (m, trackEnd tr)) 0 tracks

  fun durationMicros x = tickToMicros x (durationTicks x)

  (* ---------------- track operations ---------------- *)
  fun isEndOfTrack (Meta EndOfTrack) = true
    | isEndOfTrack _ = false

  fun chanOf ev =
    case ev of
        NoteOff { chan, ... } => SOME chan
      | NoteOn { chan, ... } => SOME chan
      | KeyPressure { chan, ... } => SOME chan
      | ControlChange { chan, ... } => SOME chan
      | ProgramChange { chan, ... } => SOME chan
      | ChannelPressure { chan, ... } => SOME chan
      | PitchBend { chan, ... } => SOME chan
      | _ => NONE

  (* ticks in rising order, no EndOfTrack -> track ending at endTick *)
  fun closeAt (xs : (int * event) list, endTick) : track =
    let
      fun go ([], prev, acc) = List.rev ((endTick - prev, Meta EndOfTrack) :: acc)
        | go ((t, ev) :: rest, prev, acc) = go (rest, t, (t - prev, ev) :: acc)
    in
      go (xs, 0, [])
    end

  fun merge (ts : track list) : track =
    let
      (* absolute events of one track without EndOfTrack, newest first,
         pushed on acc; also the latest end tick *)
      fun ofTrack (tr, (acc0, end0)) =
        let
          fun go ([], tick, acc) = (acc, Int.max (end0, tick))
            | go ((d, ev) :: rest, tick, acc) =
                let val t = addTick (tick, d)
                in go (rest, t, if isEndOfTrack ev then acc else (t, ev) :: acc) end
        in
          go (tr, 0, acc0)
        end
      val (racc, endTick) = List.foldl ofTrack ([], 0) ts
    in
      closeAt (sortBy tickLe (List.rev racc), endTick)
    end

  fun toFormat0 ({ division, tracks, ... } : smf) : smf =
    { format = 0, division = division, tracks = [merge tracks] }

  fun splitByChannel (tr : track) : track list =
    let
      val per = Array.array (16, [] : (int * event) list)
      fun go ([], tick, first) = (tick, first)
        | go ((d, ev) :: rest, tick, first) =
            let val t = addTick (tick, d)
            in
              if isEndOfTrack ev then go (rest, t, first)
              else
                case chanOf ev of
                    NONE => go (rest, t, (t, ev) :: first)
                  | SOME c =>
                      if c < 0 orelse c > 15 then go (rest, t, (t, ev) :: first)
                      else (Array.update (per, c, (t, ev) :: Array.sub (per, c));
                            go (rest, t, first))
            end
      val (endTick, first) = go (tr, 0, [])
      fun chans (c, acc) =
        if c < 0 then acc
        else
          case Array.sub (per, c) of
              [] => chans (c - 1, acc)
            | xs => chans (c - 1, closeAt (List.rev xs, endTick) :: acc)
    in
      closeAt (List.rev first, endTick) :: chans (15, [])
    end

  fun toFormat1 (x as { format, division, tracks } : smf) : smf =
    if format = 1 then x
    else { format = 1, division = division, tracks = splitByChannel (merge tracks) }

  (* keep the events that `keep` accepts; the delta-times of the others
     are added to the next event kept. Returns the track and the time left
     over after the last event kept. *)
  fun keepEvents keep (tr : track) : track * int =
    let
      fun go ([], pending, acc) = (List.rev acc, pending)
        | go ((d, ev) :: rest, pending, acc) =
            if d < 0 then raise Malformed "negative delta-time"
            else
              let val p = addTick (pending, d)
              in
                if keep ev then go (rest, 0, (p, ev) :: acc)
                else go (rest, p, acc)
              end
    in
      go (tr, 0, [])
    end

  fun filterChannel c (tr : track) : track =
    #1 (keepEvents (fn ev => case chanOf ev of NONE => true | SOME k => k = c) tr)

  fun concat (a : track) (b : track) : track =
    case b of
        [] => a
      | (d, ev) :: rest =>
          let
            val (a', pending) = keepEvents (not o isEndOfTrack) a
            fun app ([], tail) = tail
              | app (x :: xs, tail) = app (xs, x :: tail)
          in
            app (List.rev a', (addTick (pending, d), ev) :: rest)
          end

  (* ---------------- notes ---------------- *)
  type note = { start : int, duration : int, chan : int, note : int, vel : int }

  fun notes (tr : track) : note list =
    let
      (* per channel and key, a queue of sounding notes as (front, back)
         lists of (sequence number, start tick, velocity) *)
      val sounding =
        Array.array (2048, ([], []) : (int * int * int) list * (int * int * int) list)
      fun keyOk (c, n) = c >= 0 andalso c <= 15 andalso n >= 0 andalso n <= 127
      fun push (k, x) =
        let val (f, b) = Array.sub (sounding, k)
        in Array.update (sounding, k, (f, x :: b)) end
      fun pop k =
        case Array.sub (sounding, k) of
            (x :: f, b) => (Array.update (sounding, k, (f, b)); SOME x)
          | ([], []) => NONE
          | ([], b) =>
              (case List.rev b of
                   x :: f => (Array.update (sounding, k, (f, [])); SOME x)
                 | [] => NONE)
      fun close (c, n, t, done) =
        case pop (c * 128 + n) of
            NONE => done
          | SOME (seq, st, vel) =>
              (seq, { start = st, duration = t - st, chan = c, note = n, vel = vel })
              :: done
      fun go ([], tick, seq, done) = (tick, seq, done)
        | go ((d, ev) :: rest, tick, seq, done) =
            let val t = addTick (tick, d)
            in
              case ev of
                  NoteOn { chan, note, vel } =>
                    if not (keyOk (chan, note)) then go (rest, t, seq, done)
                    else if vel > 0 then
                      (push (chan * 128 + note, (seq, t, vel));
                       go (rest, t, seq + 1, done))
                    else go (rest, t, seq, close (chan, note, t, done))
                | NoteOff { chan, note, ... } =>
                    if keyOk (chan, note)
                    then go (rest, t, seq, close (chan, note, t, done))
                    else go (rest, t, seq, done)
                | _ => go (rest, t, seq, done)
            end
      val (endTick, count, done) = go (tr, 0, 0, [])
      (* close what is still sounding at the end of the track *)
      fun drainKey (k, done) =
        case pop k of
            NONE => done
          | SOME (seq, st, vel) =>
              drainKey (k, (seq, { start = st, duration = endTick - st,
                                   chan = k div 128, note = k mod 128, vel = vel })
                           :: done)
      fun drain (k, done) = if k >= 2048 then done else drain (k + 1, drainKey (k, done))
      val done = drain (0, done)
      (* back into NoteOn order *)
      val slots = Array.array (count, NONE : note option)
      val () = List.app (fn (seq, n) => Array.update (slots, seq, SOME n)) done
    in
      Array.foldr (fn (SOME n, acc) => n :: acc | (NONE, acc) => acc) [] slots
    end

  fun fromNotes (ns : note list) : track =
    let
      fun bad what = raise Malformed ("fromNotes: " ^ what)
      fun checkNote ({ start, duration, chan, note, vel } : note) =
        if chan < 0 orelse chan > 15 then bad "channel outside 0..15"
        else if note < 0 orelse note > 127 then bad "note outside 0..127"
        else if vel < 1 orelse vel > 127 then bad "velocity outside 1..127"
        else if start < 0 then bad "negative start"
        else if duration < 0 then bad "negative duration"
        else if start > maxTick orelse duration > maxTick - start
        then bad "end above 2^31-1"
        else ()
      val () = List.app checkNote ns
      fun noteLe (a : note, b : note) =
        if #start a <> #start b then #start a < #start b
        else if #duration a <> #duration b then #duration a < #duration b
        else if #chan a <> #chan b then #chan a < #chan b
        else if #note a <> #note b then #note a < #note b
        else #vel a <= #vel b
      val sorted = sortBy noteLe ns
      (* (tick, rank, event): on one tick rank 0 (ends of earlier notes)
         comes before rank 1 (starts) and rank 2 (ends of zero-length
         notes) *)
      fun onOf ({ start, chan, note, vel, ... } : note) =
        (start, 1, NoteOn { chan = chan, note = note, vel = vel })
      fun offOf ({ start, duration, chan, note, ... } : note) =
        (start + duration, if duration = 0 then 2 else 0,
         NoteOff { chan = chan, note = note, vel = 0 })
      fun evLe ((t1, r1, _) : int * int * event, (t2, r2, _) : int * int * event) =
        t1 < t2 orelse (t1 = t2 andalso r1 <= r2)
      val evs = sortBy evLe (List.revAppend (List.rev (tmap onOf sorted), tmap offOf sorted))
      fun go ([], prev, acc) = List.rev ((0, Meta EndOfTrack) :: acc)
        | go ((t, _, ev) :: rest, prev, acc) = go (rest, t, (t - prev, ev) :: acc)
    in
      go (evs, 0, [])
    end
end
