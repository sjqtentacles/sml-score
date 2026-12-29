(* Tests for sml-score: exact-rational durations, tick conversion, transpose
   via sml-music, score->MIDI event rendering, and deterministic .mid bytes.
   Reference values are computed by hand / from the MIDI + music specs. *)

structure Tests =
struct
  open Harness
  structure R = Score.Rat

  fun pitch s = valOf (Music.parseNote s)

  fun ratStr r = R.toString r
  fun checkRat name (expected, actual) = checkString name (expected, ratStr actual)

  (* render a (delta, event) as "delta status [d0,d1,...]" *)
  fun evStr (delta, ev) =
    let
      val (status, data) = Score.eventStatusData ev
    in
      Int.toString delta ^ " " ^ Int.toString status
      ^ " [" ^ String.concatWith "," (List.map Int.toString data) ^ "]"
    end

  fun fmtReal n r =
    let val s = Real.fmt (StringCvt.FIX (SOME n)) r
    in if String.isPrefix "~" s then "-" ^ String.extract (s, 1, NONE) else s end

  val ppq = 480

  fun runAll () =
    let
      val () = section "Rat: construction / reduction"
      val () = checkRat "2/4 -> 1/2" ("1/2", R.rat (2, 4))
      val () = checkRat "6/3 -> 2" ("2", R.rat (6, 3))
      val () = checkRat "sign moves to num" ("-1/2", R.rat (1, ~2))
      val () = checkInt "num of 3/2" (3, R.num (R.rat (3, 2)))
      val () = checkInt "den of 3/2" (2, R.den (R.rat (3, 2)))

      val () = section "Rat: arithmetic"
      val () = checkRat "1/2 + 1/3 = 5/6" ("5/6", R.add (R.rat (1,2), R.rat (1,3)))
      val () = checkRat "3/4 - 1/4 = 1/2" ("1/2", R.sub (R.rat (3,4), R.rat (1,4)))
      val () = checkRat "2/3 * 3/4 = 1/2" ("1/2", R.mul (R.rat (2,3), R.rat (3,4)))
      val () = checkRat "1/2 / 1/4 = 2"   ("2", R.divide (R.rat (1,2), R.rat (1,4)))
      val () = checkBool "compare 1/3 < 1/2" (true, R.compare (R.rat(1,3), R.rat(1,2)) = LESS)
      val () = checkBool "eq 2/4 1/2" (true, R.eq (R.rat(2,4), R.rat(1,2)))
      val () = checkRaises "rat div by zero" (fn () => R.rat (1, 0))

      val () = section "Note values (quarter-note beats)"
      val () = checkRat "whole = 4" ("4", Score.whole)
      val () = checkRat "half = 2" ("2", Score.half)
      val () = checkRat "quarter = 1" ("1", Score.quarter)
      val () = checkRat "eighth = 1/2" ("1/2", Score.eighth)
      val () = checkRat "sixteenth = 1/4" ("1/4", Score.sixteenth)
      val () = checkRat "dotted quarter = 3/2" ("3/2", Score.dotted Score.quarter)
      val () = checkRat "double-dotted quarter = 7/4" ("7/4", Score.doubleDotted Score.quarter)
      val () = checkRat "triplet eighth = 1/3" ("1/3", Score.triplet Score.eighth)

      val () = section "Duration -> ticks (PPQ = 480)"
      val () = checkInt "quarter = 480" (480, Score.beatsToTicks ppq Score.quarter)
      val () = checkInt "half = 960" (960, Score.beatsToTicks ppq Score.half)
      val () = checkInt "whole = 1920" (1920, Score.beatsToTicks ppq Score.whole)
      val () = checkInt "eighth = 240" (240, Score.beatsToTicks ppq Score.eighth)
      val () = checkInt "sixteenth = 120" (120, Score.beatsToTicks ppq Score.sixteenth)
      val () = checkInt "dotted quarter = 720" (720, Score.beatsToTicks ppq (Score.dotted Score.quarter))
      val () = checkInt "triplet eighth = 160" (160, Score.beatsToTicks ppq (Score.triplet Score.eighth))
      (* three triplet-eighths sum to one quarter (480 ticks) *)
      val tripSum = R.add (R.add (Score.triplet Score.eighth, Score.triplet Score.eighth),
                           Score.triplet Score.eighth)
      val () = checkRat "3 x triplet-eighth = 1 (quarter)" ("1", tripSum)
      val () = checkInt "3 x triplet-eighth ticks = 480" (480, Score.beatsToTicks ppq tripSum)
      val () = checkRat "ticksToBeats 480 720 = 3/2" ("3/2", Score.ticksToBeats ppq 720)

      val () = section "Transpose via sml-music"
      val c4 = pitch "C4"
      val e4 = Music.transpose c4 Music.majorThird
      val () = checkInt "C4 + M3 -> MIDI 64" (64, Music.toMidi e4)
      val () = checkString "C4 + M3 -> E4" ("E4", Music.noteName e4)
      val partC = { name = "p", channel = 0, program = 0,
                    slots = [ Score.note c4 Score.quarter 80 ] }
      val partE = Score.transposePart Music.majorThird partC
      val () = checkInt "transposePart raises pitch"
                 (64, (case #slots partE of
                          [Score.Tone { pitches = [p], ... }] => Music.toMidi p
                        | _ => ~1))

      val () = section "Chord / scale construction (sml-music)"
      val cmaj = Score.chordOf c4 Music.MajorTriad Score.half 90
      val () = checkIntList "C major triad MIDI = [60,64,67]"
                 ([60,64,67],
                  (case cmaj of
                       Score.Tone { pitches, ... } => List.map Music.toMidi pitches
                     | _ => []))
      val cMajScale = Score.scaleMelody c4 Music.Major Score.eighth 70
      val () = checkInt "C major scale has 7 notes" (7, List.length cMajScale)
      val () = checkIntList "C major scale MIDI"
                 ([60,62,64,65,67,69,71],
                  List.map (fn Score.Tone { pitches = [p], ... } => Music.toMidi p
                             | _ => ~1) cMajScale)

      val () = section "Score -> MIDI event list (3-note melody)"
      val melody = { name = "lead", channel = 0, program = 0,
                     slots = [ Score.note (pitch "C4") Score.quarter 80,
                               Score.note (pitch "E4") Score.quarter 80,
                               Score.note (pitch "G4") Score.quarter 80 ] }
      val trk = Score.partTrack ppq melody
      val () = checkStringList "melody delta track (delta status [data])"
                 ([ "0 144 [60,80]",   "480 128 [60,0]",
                    "0 144 [64,80]",   "480 128 [64,0]",
                    "0 144 [67,80]",   "480 128 [67,0]" ],
                  List.map evStr trk)

      val () = section "Absolute events: stable ordering (off before on)"
      val repeated = { name = "r", channel = 0, program = 0,
                       slots = [ Score.note (pitch "C4") Score.quarter 80,
                                 Score.note (pitch "C4") Score.quarter 80 ] }
      val abs = Score.absEvents ppq repeated
      val () = checkStringList "off precedes on at the shared tick"
                 ([ "0 NoteOn 60", "480 NoteOff 60", "480 NoteOn 60", "960 NoteOff 60" ],
                  List.map (fn (t, ev) =>
                               Int.toString t ^ " " ^
                               (case ev of
                                    Midi.NoteOn _ => "NoteOn"
                                  | Midi.NoteOff _ => "NoteOff"
                                  | _ => "?") ^ " " ^
                               (case ev of
                                    Midi.NoteOn { note, ... } => Int.toString note
                                  | Midi.NoteOff { note, ... } => Int.toString note
                                  | _ => "?")) abs)

      val () = section "Chord absEvents ordering by note"
      val chordPart = { name = "c", channel = 0, program = 0,
                        slots = [ Score.chordSlot [pitch "G4", pitch "C4", pitch "E4"]
                                                  Score.quarter 90 ] }
      val () = checkStringList "chord note-ons ascending by note"
                 ([ "0 144 [60,90]", "0 144 [64,90]", "0 144 [67,90]",
                    "480 128 [60,0]", "0 128 [64,0]", "0 128 [67,0]" ],
                  List.map evStr (Score.partTrack ppq chordPart))

      val () = section "Analysis"
      val score3 = { tempo = 120, timeSig = { num = 4, den = 4 }, ppq = ppq,
                     parts = [ melody ] }
      val () = checkRat "scoreBeats melody = 3" ("3", Score.scoreBeats score3)
      val () = checkInt "scoreTicks melody = 1440" (1440, Score.scoreTicks score3)
      val () = checkInt "noteCount = 3" (3, Score.noteCount score3)
      (* 4 quarters at 120 BPM = 2.0 s; here 3 quarters = 1.5 s *)
      val () = checkString "scoreSeconds 3q @120 = 1.500" ("1.500", fmtReal 3 (Score.scoreSeconds score3))
      val four = { tempo = 120, timeSig = { num = 4, den = 4 }, ppq = ppq,
                   parts = [ { name = "p", channel = 0, program = 0,
                               slots = [ Score.note c4 Score.whole 80 ] } ] }
      val () = checkString "scoreSeconds whole @120 = 2.000" ("2.000", fmtReal 3 (Score.scoreSeconds four))

      val () = section "noteCount counts chord members"
      val () = checkInt "chord triad counts as 3"
                 (3, Score.noteCount { tempo = 120, timeSig = { num = 4, den = 4 },
                                       ppq = ppq, parts = [ chordPart ] })

      val () = section "MIDI file bytes deterministic"
      val bytes = Score.toBytes score3
      val () = checkBool "starts with MThd" (true, String.isPrefix "MThd" bytes)
      val () = checkInt "format-1, 2 tracks (conductor + 1 part)"
                 (2, Midi.ntracks (Midi.parse bytes))
      (* canonical byte length & Adler-32 checksum captured from the build *)
      val () = checkInt "byte length" (104, String.size bytes)
      val () = checkString "checksum" ("1544428533", LargeInt.toString (Score.checksum bytes))

      val () = section "renderText (ABC-lite)"
      val () = checkString "melody text"
                 ("C4:q E4:q G4:q", Score.renderText melody)
      val () = checkString "rest + dotted + triplet labels"
                 ("z:h C4:q. E4:e3",
                  Score.renderText
                    { name = "x", channel = 0, program = 0,
                      slots = [ Score.rest Score.half,
                                Score.note c4 (Score.dotted Score.quarter) 80,
                                Score.note e4 (Score.triplet Score.eighth) 80 ] })

      val () = section "Rounding does not accumulate"
      fun partOf slots = { name = "p", channel = 0, program = 0, slots = slots }
      fun scoreOf slots = { tempo = 120, timeSig = { num = 4, den = 4 }, ppq = ppq,
                            parts = [ partOf slots ] }
      fun absStr (tick, ev) = evStr (tick, ev)
      fun sevenths n =
        List.tabulate (n, fn _ => Score.note c4 (Score.tuplet 7 4 Score.sixteenth) 80)
      val sept = Score.absEvents ppq (partOf (sevenths 7))
      val () = checkIntList "septuplet offs are at floor (480 k / 7)"
                 ([68, 137, 205, 274, 342, 411, 480],
                  List.mapPartial (fn (t, Midi.NoteOff _) => SOME t | _ => NONE) sept)
      val () = checkInt "last off = partTicks"
                 (Score.partTicks ppq (partOf (sevenths 7)), #1 (List.last sept))
      val () = checkInt "last off = partTicks after 100 sevenths"
                 (Score.partTicks ppq (partOf (sevenths 100)),
                  #1 (List.last (Score.absEvents ppq (partOf (sevenths 100)))))

      val () = section "Tones that round to zero ticks"
      val short = R.rat (1, 32)
      val () = checkStringList "on before its own off"
                 ([ "0 144 [60,80]", "0 128 [60,0]", "0 144 [62,80]", "24 128 [62,0]" ],
                  List.map absStr
                    (Score.absEvents 24 (partOf [ Score.note c4 short 80,
                                                  Score.note (pitch "D4") Score.quarter 80 ])))
      val () = checkStringList "between two longer tones of the same pitch"
                 ([ "0 144 [60,80]", "24 128 [60,0]", "24 144 [60,70]", "24 128 [60,0]",
                    "24 144 [60,90]", "48 128 [60,0]" ],
                  List.map absStr
                    (Score.absEvents 24
                       (partOf [ Score.note c4 Score.quarter 80,
                                 Score.note c4 (R.fromInt 0) 70,
                                 Score.note c4 Score.quarter 90 ])))

      val () = section "End of Track includes trailing rests"
      fun trackTicks n sc =
        List.foldl (fn ((d, _), t) => t + d) 0 (List.nth (#tracks (Score.toSmf sc), n))
      val restEnd = scoreOf [ Score.note c4 Score.quarter 80, Score.rest Score.quarter ]
      val () = checkInt "note then rest" (960, trackTicks 1 restEnd)
      val () = checkInt "rests only" (480, trackTicks 1 (scoreOf [ Score.rest Score.quarter ]))
      val () = checkInt "no trailing rest" (480, trackTicks 1 (scoreOf [ Score.note c4 Score.quarter 80 ]))
      val () = checkString "bytes end 80 3C 00, 83 60 FF 2F 00"
                 ("80 3C 00 83 60 FF 2F 00",
                  let val b = Score.toBytes restEnd
                  in Midi.toHex (String.extract (b, String.size b - 8, NONE)) end)

      val () = section "Scores that MIDI cannot hold"
      fun checkInvalid name (problem, sc) =
        checkString name
          (problem, (ignore (Score.toBytes sc); "written")
                    handle Score.Invalid msg => msg
                         | e => exnName e)
      fun withPart (channel, program) =
        { tempo = 120, timeSig = { num = 4, den = 4 }, ppq = ppq,
          parts = [ { name = "p", channel = channel, program = program,
                      slots = [ Score.note c4 Score.quarter 80 ] } ] }
      fun withHead (tempo, num, den, ppq) =
        { tempo = tempo, timeSig = { num = num, den = den }, ppq = ppq,
          parts = [] : Score.part list }
      val () = checkInvalid "channel 16" ("part 1: channel 16 is not in 0..15", withPart (16, 0))
      val () = checkInvalid "channel 15" ("written", withPart (15, 127))
      val () = checkInvalid "program 128" ("part 1: program 128 is not in 0..127", withPart (0, 128))
      val () = checkInvalid "velocity 128"
                 ("part 1, slot 2: velocity 128 is not in 0..127",
                  scoreOf [ Score.rest Score.quarter, Score.note c4 Score.quarter 128 ])
      val () = checkInvalid "note 128"
                 ("part 1, slot 1: MIDI note 128 is not in 0..127",
                  scoreOf [ Score.note (Music.fromMidi 128) Score.quarter 80 ])
      val () = checkInvalid "negative duration"
                 ("part 1, slot 2: negative duration",
                  scoreOf [ Score.note c4 Score.quarter 80, Score.note c4 (R.rat (~1, 2)) 80 ])
      val () = checkInvalid "rest back past the start"
                 ("part 1, slot 1: ends before the start of the part",
                  scoreOf [ Score.rest (R.rat (~1, 2)) ])
      val () = checkInvalid "slot after a rest back past the start"
                 ("part 1, slot 2: ends before the start of the part",
                  scoreOf [ Score.note c4 Score.quarter 80, Score.rest (R.rat (~3, 2)),
                            Score.note c4 Score.whole 80 ])
      val overlap = scoreOf [ Score.note c4 Score.quarter 80, Score.rest (R.rat (~1, 2)),
                              Score.note (pitch "E4") Score.quarter 80 ]
      val () = checkInvalid "negative rest for an overlap" ("written", overlap)
      val () = checkStringList "events of the overlap"
                 ([ "0 144 [60,80]", "240 144 [64,80]", "480 128 [60,0]", "720 128 [64,0]" ],
                  List.map absStr (Score.absEvents ppq (hd (#parts overlap))))
      val () = checkInt "track ends at its last event after a negative last rest"
                 (480, trackTicks 1 (scoreOf [ Score.note c4 Score.quarter 80,
                                               Score.rest (R.rat (~1, 2)) ])
                       handle Score.Invalid _ => ~1)
      val () = checkInvalid "ppq 0" ("ppq 0 is not in 1..32767", withHead (120, 4, 4, 0))
      val () = checkInvalid "ppq 32768" ("ppq 32768 is not in 1..32767", withHead (120, 4, 4, 32768))
      val () = checkInvalid "x/3 time"
                 ("time signature denominator 3 is not a power of two", withHead (120, 4, 3, 480))
      val () = checkInvalid "tempo 0" ("tempo 0 is not in 4..60000000", withHead (0, 4, 4, 480))
      val () = checkInvalid "tempo -5" ("tempo -5 is not in 4..60000000", withHead (~5, 4, 4, 480))
      val () = checkInvalid "tempo 3" ("tempo 3 is not in 4..60000000", withHead (3, 4, 4, 480))
      val () = checkInvalid "tempo 4" ("written", withHead (4, 4, 4, 480))
      val () = checkInvalid "tempo 60000000" ("written", withHead (60000000, 4, 4, 480))
      val () = checkInvalid "tempo 60000001"
                 ("tempo 60000001 is not in 4..60000000", withHead (60000001, 4, 4, 480))
      val () = checkInt "validate reports every problem"
                 (3, List.length (Score.validate (withHead (0, 0, 4, 0))))
      val () = checkRaises "scoreSeconds at tempo 0"
                 (fn () => Score.scoreSeconds (withHead (0, 4, 4, 480)))

      val () = section "Products past 2^31"
      val long = R.rat (4474681, 840)
      (* the common denominator, 16 * 9 * 5 * 7 * 11 * 13 * 17 * 19 * 23, is past 2^31 *)
      val mixed = scoreOf (List.map (fn d => Score.note c4 (R.rat (1, d)) 80)
                                    [ 7, 11, 13, 17, 19, 23, 16, 9, 5 ])
      val () = checkInt "many different tuplets" (402, trackTicks 1 mixed handle Overflow => ~1)
      val () = checkInt "partTicks of many different tuplets"
                 (402, Score.partTicks ppq (hd (#parts mixed)) handle Overflow => ~1)
      fun ratOr f = f () handle Overflow => R.fromInt ~1
      val () = checkInt "beatsToTicks"
                 (2556960, Score.beatsToTicks ppq long handle Overflow => ~1)
      val () = checkRat "add" ("2237341/420", ratOr (fn () => R.add (long, R.rat (1, 840))))
      val () = checkRat "sub" ("5327", ratOr (fn () => R.sub (long, R.rat (1, 840))))
      val () = checkRat "mul" ("1", ratOr (fn () => R.mul (long, R.rat (840, 4474681))))
      val () = checkBool "compare"
                 (true, (R.compare (long, R.rat (4474680, 839)) = LESS) handle Overflow => false)

      val () = section "eventStatusData: system events"
      val () = checkString "SysEx" ("0 240 []", evStr (0, Midi.SysEx "\001\247"))
      val () = checkString "SysExEscape" ("0 247 []", evStr (0, Midi.SysExEscape "\001\247"))
    in
      Harness.run ()
    end

  val run = runAll
end
