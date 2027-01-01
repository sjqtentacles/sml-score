(* music.sml - music theory primitives in pure Standard ML.

   Pitches are spelled (letter + signed accidental + octave). Letters are
   indexed 0..6 in the musical alphabet starting at C: C D E F G A B. This
   makes "next letter" arithmetic (for diatonic scale and chord spelling) a
   simple mod-7 step that also tracks octave wraps at C. *)

structure Music :> MUSIC =
struct

  type pitch = { letter : int, acc : int, oct : int }

  (* letter index 0..6 = C D E F G A B *)
  val letterChars = "CDEFGAB"
  val letterSemis = Vector.fromList [0, 2, 4, 5, 7, 9, 11]   (* semitone of natural letter *)

  fun letterSemi li = Vector.sub (letterSemis, li)
  fun letterChar li = String.sub (letterChars, li)

  fun letterIndex c =
    case c of
        #"C" => SOME 0 | #"D" => SOME 1 | #"E" => SOME 2 | #"F" => SOME 3
      | #"G" => SOME 4 | #"A" => SOME 5 | #"B" => SOME 6 | _ => NONE

  fun mk (letter, acc, oct) = { letter = letter, acc = acc, oct = oct }

  fun octave ({ oct, ... } : pitch) = oct

  fun toMidi ({ letter, acc, oct } : pitch) =
    12 * (oct + 1) + letterSemi letter + acc

  fun pitchClass p = (toMidi p) mod 12

  (* ---- naming ---- *)
  fun accString acc =
    if acc > 0 then String.implode (List.tabulate (acc, fn _ => #"#"))
    else if acc < 0 then String.implode (List.tabulate (~acc, fn _ => #"b"))
    else ""

  fun octString oct =
    if oct < 0 then "-" ^ Int.toString (~oct) else Int.toString oct

  fun pitchClassName ({ letter, acc, ... } : pitch) =
    String.str (letterChar letter) ^ accString acc

  fun noteName (p as { oct, ... } : pitch) =
    pitchClassName p ^ octString oct

  (* canonical sharp spelling for a pitch class 0..11 *)
  val sharpLetter = Vector.fromList [0, 0, 1, 1, 2, 3, 3, 4, 4, 5, 5, 6] (* letter index *)
  val sharpAcc    = Vector.fromList [0, 1, 0, 1, 0, 0, 1, 0, 1, 0, 1, 0] (* accidental *)

  fun fromMidi m =
    let
      val pc = m mod 12
      val oct = (m div 12) - 1
    in
      mk (Vector.sub (sharpLetter, pc), Vector.sub (sharpAcc, pc), oct)
    end

  (* flat spelling for a pitch class 0..11 *)
  val flatLetter = Vector.fromList [0, 1, 1, 2, 2, 3, 4, 4, 5, 5, 6, 6]
  val flatAcc    = Vector.fromList [0, ~1, 0, ~1, 0, 0, ~1, 0, ~1, 0, ~1, 0]

  fun fromMidiFlat m =
    mk (Vector.sub (flatLetter, m mod 12), Vector.sub (flatAcc, m mod 12), (m div 12) - 1)

  (* strict integer parse: optional - / ~ then digits only; NONE beyond three
     significant digits, so an octave can never overflow a 32-bit Int *)
  fun parseIntStrict s =
    let
      val cs = String.explode s
      val (neg, ds) =
        case cs of
            (#"-" :: t) => (true, t)
          | (#"~" :: t) => (true, t)
          | _ => (false, cs)
      fun dropZeros (#"0" :: t) = dropZeros t
        | dropZeros t = t
    in
      if not (List.null ds) andalso List.all Char.isDigit ds
         andalso List.length (dropZeros ds) <= 3 then
        let val mag = List.foldl (fn (c, a) => a * 10 + (Char.ord c - Char.ord #"0")) 0 ds
        in SOME (if neg then ~mag else mag) end
      else NONE
    end

  fun parseNote s =
    case String.explode s of
        [] => NONE
      | (l :: rest) =>
          (case letterIndex l of
               NONE => NONE
             | SOME li =>
                 let
                   fun accs (#"#" :: r) a = accs r (a + 1)
                     | accs (#"b" :: r) a = accs r (a - 1)
                     | accs r a = (r, a)
                   val (r2, acc) = accs rest 0
                 in
                   case parseIntStrict (String.implode r2) of
                       SOME oct => SOME (mk (li, acc, oct))
                     | NONE => NONE
                 end)

  (* ---- frequencies ---- *)
  fun freqEqual p = 440.0 * Math.pow (2.0, Real.fromInt (toMidi p - 69) / 12.0)
  val frequency = freqEqual

  (* 5-limit just-intonation ratios per semitone within an octave *)
  val justNum = Vector.fromList [1, 16, 9, 6, 5, 4, 45, 3, 8, 5, 9, 15]
  val justDen = Vector.fromList [1, 15, 8, 5, 4, 3, 32, 2, 5, 3, 5,  8]

  fun freqJust tonic p =
    let
      val base = freqEqual tonic
      val semis = toMidi p - toMidi tonic
      val oct = semis div 12          (* floor division (SML) *)
      val step = semis mod 12         (* 0..11 *)
      val ratio = Real.fromInt (Vector.sub (justNum, step))
                  / Real.fromInt (Vector.sub (justDen, step))
    in
      base * ratio * Math.pow (2.0, Real.fromInt oct)
    end

  fun centsBetween a b =
    1200.0 * Math.ln (freqEqual b / freqEqual a) / Math.ln 2.0

  (* ---- intervals ---- *)
  fun interval (a, b) = toMidi b - toMidi a
  fun transpose p n = fromMidi (toMidi p + n)
  fun octaveUp ({ letter, acc, oct } : pitch) = mk (letter, acc, oct + 1)
  fun octaveDown ({ letter, acc, oct } : pitch) = mk (letter, acc, oct - 1)

  val unison = 0
  val minorSecond = 1
  val majorSecond = 2
  val minorThird = 3
  val majorThird = 4
  val perfectFourth = 5
  val tritone = 6
  val perfectFifth = 7
  val minorSixth = 8
  val majorSixth = 9
  val minorSeventh = 10
  val majorSeventh = 11
  val octaveInterval = 12

  (* ---- scales ---- *)
  datatype scaleType =
      Major | NaturalMinor | HarmonicMinor | MelodicMinor
    | Ionian | Dorian | Phrygian | Lydian | Mixolydian | Aeolian | Locrian
    | MajorPentatonic | MinorPentatonic | Chromatic | WholeTone
    | Blues | HarmonicMajor | Altered | LydianDominant | PhrygianDominant
    | HungarianMinor | DiminishedWholeHalf | DiminishedHalfWhole
    | BebopDominant | BebopMajor

  fun scaleOffsets st =
    case st of
        Major           => [0,2,4,5,7,9,11]
      | Ionian          => [0,2,4,5,7,9,11]
      | NaturalMinor    => [0,2,3,5,7,8,10]
      | Aeolian         => [0,2,3,5,7,8,10]
      | HarmonicMinor   => [0,2,3,5,7,8,11]
      | MelodicMinor    => [0,2,3,5,7,9,11]
      | Dorian          => [0,2,3,5,7,9,10]
      | Phrygian        => [0,1,3,5,7,8,10]
      | Lydian          => [0,2,4,6,7,9,11]
      | Mixolydian      => [0,2,4,5,7,9,10]
      | Locrian         => [0,1,3,5,6,8,10]
      | MajorPentatonic => [0,2,4,7,9]
      | MinorPentatonic => [0,3,5,7,10]
      | Chromatic       => [0,1,2,3,4,5,6,7,8,9,10,11]
      | WholeTone       => [0,2,4,6,8,10]
      | Blues               => [0,3,5,6,7,10]
      | HarmonicMajor       => [0,2,4,5,7,8,11]
      | Altered             => [0,1,3,4,6,8,10]
      | LydianDominant      => [0,2,4,6,7,9,10]
      | PhrygianDominant    => [0,1,4,5,7,8,10]
      | HungarianMinor      => [0,2,3,6,7,8,11]
      | DiminishedWholeHalf => [0,2,3,5,6,8,9,11]
      | DiminishedHalfWhole => [0,1,3,4,6,7,9,10]
      | BebopDominant       => [0,2,4,5,7,9,10,11]
      | BebopMajor          => [0,2,4,5,7,8,9,11]

  (* letter steps from the root, for the scales that are spelled by letter; NONE
     for the symmetric scales, which have no letter pattern of their own *)
  fun scaleLetters st =
    case st of
        MajorPentatonic => SOME [0,1,2,4,5]
      | MinorPentatonic => SOME [0,2,3,4,6]
      | Chromatic => NONE | WholeTone => NONE
      (* six and eight note scales use one letter twice: the blues scale has
         both the flat and the natural fifth, the diminished and bebop scales
         double the letter named in their usual spelling *)
      | Blues               => SOME [0,2,3,4,4,6]
      | DiminishedWholeHalf => SOME [0,1,2,3,4,5,5,6]
      | DiminishedHalfWhole => SOME [0,1,2,2,3,4,5,6]
      | BebopDominant       => SOME [0,1,2,3,4,5,6,6]
      | BebopMajor          => SOME [0,1,2,3,4,5,5,6]
      | _ => SOME [0,1,2,3,4,5,6]

  (* spell a sequence given a per-note letter step from the root letter. *)
  fun spellByLetters root letterSteps offs =
    let
      val L0 = #letter (root : pitch)
      val rootMidi = toMidi root
      val rootOct = #oct root
      fun build (_, [], _) = []
        | build (i, ls :: lss, off :: offrest) =
            let
              val li = L0 + ls
              val letter = li mod 7
              val octBump = li div 7
              val oct = rootOct + octBump
              val target = rootMidi + off
              val nat = 12 * (oct + 1) + letterSemi letter
              val acc = target - nat
            in
              mk (letter, acc, oct) :: build (i + 1, lss, offrest)
            end
        | build _ = []
    in
      build (0, letterSteps, offs)
    end

  fun scale root st =
    let val offs = scaleOffsets st
    in
      case scaleLetters st of
          SOME steps => spellByLetters root steps offs
        | NONE =>
            let
              (* the root as given, the rest in flats if the root is flat *)
              val spell = if #acc root < 0 then fromMidiFlat else fromMidi
            in
              List.map (fn 0 => root | n => spell (toMidi root + n)) offs
            end
    end

  (* the pitch a number of letters and semitones away, spelled on that letter *)
  fun spellStep root (letters, semis) =
    List.hd (spellByLetters root [letters] [semis])

  (* ---- chords ---- *)
  datatype chordType =
      MajorTriad | MinorTriad | DimTriad | AugTriad
    | Maj7 | Min7 | Dom7 | Dim7 | HalfDim7
    | Sus2 | Sus4 | Maj6 | Min6 | MinMaj7 | Aug7 | AugMaj7
    | Dom9 | Maj9 | Min9 | Dom11 | Min11 | Dom13 | Maj13
    | Add9 | SixNine | Dom7b5 | Dom7b9 | Dom7Sharp9 | Dom7Sharp11 | Power

  fun chordOffsets ct =
    case ct of
        MajorTriad => [0,4,7]
      | MinorTriad => [0,3,7]
      | DimTriad   => [0,3,6]
      | AugTriad   => [0,4,8]
      | Maj7       => [0,4,7,11]
      | Min7       => [0,3,7,10]
      | Dom7       => [0,4,7,10]
      | Dim7       => [0,3,6,9]
      | HalfDim7   => [0,3,6,10]
      | Sus2        => [0,2,7]
      | Sus4        => [0,5,7]
      | Maj6        => [0,4,7,9]
      | Min6        => [0,3,7,9]
      | MinMaj7     => [0,3,7,11]
      | Aug7        => [0,4,8,10]
      | AugMaj7     => [0,4,8,11]
      | Dom9        => [0,4,7,10,14]
      | Maj9        => [0,4,7,11,14]
      | Min9        => [0,3,7,10,14]
      | Dom11       => [0,4,7,10,14,17]
      | Min11       => [0,3,7,10,14,17]
      | Dom13       => [0,4,7,10,14,21]
      | Maj13       => [0,4,7,11,14,21]
      | Add9        => [0,4,7,14]
      | SixNine     => [0,4,7,9,14]
      | Dom7b5      => [0,4,6,10]
      | Dom7b9      => [0,4,7,10,13]
      | Dom7Sharp9  => [0,4,7,10,15]
      | Dom7Sharp11 => [0,4,7,10,18]
      | Power       => [0,7]

  (* letter steps from the root for the chords that are not plain stacked
     thirds: a second is one letter up, a fourth three, a sixth five, a ninth
     eight, an eleventh ten, a thirteenth twelve. NONE = stacked thirds. *)
  fun chordLetters ct =
    case ct of
        Sus2        => SOME [0,1,4]
      | Sus4        => SOME [0,3,4]
      | Maj6        => SOME [0,2,4,5]
      | Min6        => SOME [0,2,4,5]
      | Dom13       => SOME [0,2,4,6,8,12]
      | Maj13       => SOME [0,2,4,6,8,12]
      | Add9        => SOME [0,2,4,8]
      | SixNine     => SOME [0,2,4,5,8]
      | Dom7Sharp11 => SOME [0,2,4,6,10]
      | Power       => SOME [0,4]
      | _ => NONE

  fun chord root ct =
    let
      val offs = chordOffsets ct
      val letterSteps =
        case chordLetters ct of
            SOME steps => steps
          | NONE => List.tabulate (List.length offs, fn i => 2 * i)
    in
      spellByLetters root letterSteps offs
    end

  fun invert notes k =
    let
      val n = List.length notes
    in
      if n = 0 then []
      else
        let
          val k = k mod n
          val front = List.take (notes, k)
          val back = List.drop (notes, k)
        in
          back @ List.map octaveUp front
        end
    end

  (* sort + dedup a small int list (insertion sort) *)
  fun insSorted (x, []) = [x]
    | insSorted (x, y :: ys) =
        if x < y then x :: y :: ys
        else if x = y then y :: ys
        else y :: insSorted (x, ys)
  fun sortUniq xs = List.foldr insSorted [] xs

  val chordShapes =
    [ ([0,4,7],    "major")
    , ([0,3,7],    "minor")
    , ([0,3,6],    "diminished")
    , ([0,4,8],    "augmented")
    , ([0,4,7,11], "major7")
    , ([0,3,7,10], "minor7")
    , ([0,4,7,10], "dominant7")
    , ([0,3,6,9],  "diminished7")
    , ([0,3,6,10], "half-diminished7") ]

  fun lookupShape offs =
    case List.find (fn (k, _) => k = offs) chordShapes of
        SOME (_, name) => SOME name
      | NONE => NONE

  fun chordName notes =
    let
      fun tryRoot r =
        let
          val rpc = pitchClass r
          val offs = sortUniq (List.map (fn p => (pitchClass p - rpc) mod 12) notes)
        in
          case lookupShape offs of
              SOME q => SOME (pitchClassName r ^ " " ^ q)
            | NONE => NONE
        end
      fun firstSome [] = NONE
        | firstSome (p :: t) =
            (case tryRoot p of SOME x => SOME x | NONE => firstSome t)
    in
      firstSome notes
    end

  (* ---- keys ---- *)
  fun keySignature root =
    List.foldl (fn (p : pitch, a) => a + #acc p) 0 (scale root Major)

  fun relativeMinor root = spellStep root (~2, ~3)
  fun relativeMajor root = spellStep root (2, 3)

  (* Entry i is the major tonic whose signature is i fifths above the root's,
     respelled once a signature would leave the usual range of 6 flats to 6
     sharps. A tonic k fifths from C is on letter 4*k mod 7, and gains one sharp
     for every 7 fifths counted from F (k = ~1). *)
  fun circleOfFifths root =
    let
      val sig0 = keySignature root
      fun entry 0 = root
        | entry i =
            let
              val k0 = sig0 + i
              val k = if k0 >= ~6 andalso k0 <= 6 then k0 else (k0 + 5) mod 12 - 5
              val letter = (4 * k) mod 7
              val acc = (k + 1) div 7
              val natural = toMidi root + 7 * i - acc - letterSemi letter
            in
              mk (letter, acc, natural div 12 - 1)
            end
    in
      List.tabulate (12, entry)
    end

  (* ================================================================== *)
  (* Additions. Everything above this line is the original library; the  *)
  (* code below only adds names.                                         *)
  (* ================================================================== *)

  (* ---- building, inspecting and comparing pitches ---- *)

  (* bound on accidentals and octaves accepted by `make`, the same bound
     `parseNote` puts on octaves; it keeps every MIDI number far inside a
     32-bit int *)
  val fieldLimit = 999

  fun make { letter = c, accidental = a, octave = oct } =
    case letterIndex c of
        NONE => NONE
      | SOME li =>
          if a < ~fieldLimit orelse a > fieldLimit
             orelse oct < ~fieldLimit orelse oct > fieldLimit
          then NONE
          else SOME (mk (li, a, oct))

  fun letter (p : pitch) = letterChar (#letter p)
  fun accidental (p : pitch) = #acc p

  (* diatonic position: the count of letter names above C0, ignoring
     accidentals. A pitch is fixed by its position and its MIDI number. *)
  fun dpos (p : pitch) = 7 * #oct p + #letter p

  fun fromPos (pos, midi) =
    let
      val li = pos mod 7
      val oct = pos div 7
    in
      mk (li, midi - (12 * (oct + 1) + letterSemi li), oct)
    end

  fun shiftOctaves (p : pitch, k) = mk (#letter p, #acc p, #oct p + k)

  fun eq (a : pitch, b : pitch) =
    #letter a = #letter b andalso #acc a = #acc b andalso #oct a = #oct b

  fun enharmonic (a, b) = toMidi a = toMidi b

  fun compare (a : pitch, b : pitch) =
    case Int.compare (toMidi a, toMidi b) of
        EQUAL => Int.compare (dpos a, dpos b)
      | ord => ord

  fun inMidiRange p = let val m = toMidi p in m >= 0 andalso m <= 127 end
  fun toMidiOpt p = if inMidiRange p then SOME (toMidi p) else NONE

  (* the octave in which a letter `off` semitones above its C (accidental
     included) reaches MIDI number m, which must be possible. Dividing m first
     keeps every step inside the int range for any m. *)
  fun octaveOf (m, off) = m div 12 + (m mod 12 - off) div 12 - 1

  (* insertion sort for the short lists built below (at most a few dozen
     entries, never input-sized); `le` must be a total order *)
  fun sortSmall le xs =
    let
      fun ins (x, []) = [x]
        | ins (x, y :: ys) = if le (x, y) then x :: y :: ys else y :: ins (x, ys)
    in
      List.foldr ins [] xs
    end

  (* ---- spelled intervals ---- *)

  datatype quality = Perfect | Maj | Min | Augmented of int | Diminished of int

  (* steps = letter names moved (number - 1), semis = semitones moved, both
     for the upward form; neg turns the whole interval downward. A perfect
     unison is never negative, and a unison never has negative semis, so equal
     intervals have equal representations. *)
  type ivl = { neg : bool, steps : int, semis : int }

  val ivlLimit = 100000

  (* semitones of the major or perfect interval spanning `steps` letters *)
  fun majorSemis steps = 12 * (steps div 7) + letterSemi (steps mod 7)

  fun perfectClass steps =
    case steps mod 7 of 0 => true | 3 => true | 4 => true | _ => false

  fun mkIvl (neg, steps, semis) : ivl =
    { neg = neg andalso not (steps = 0 andalso semis = 0), steps = steps, semis = semis }

  fun ivl (q, n) =
    if n = 0 orelse n > ivlLimit orelse n < ~ivlLimit then NONE
    else
      let
        val steps = abs n - 1
        val pc = perfectClass steps
        fun counted k = k >= 1 andalso k <= ivlLimit
        val delta =
          case q of
              Perfect => if pc then SOME 0 else NONE
            | Maj => if pc then NONE else SOME 0
            | Min => if pc then NONE else SOME (~1)
            | Augmented k => if counted k then SOME k else NONE
            | Diminished k =>
                if counted k then SOME (if pc then ~k else ~k - 1) else NONE
      in
        case delta of
            NONE => NONE
          | SOME d =>
              let val semis = majorSemis steps + d
              in
                (* there is no diminished unison *)
                if steps = 0 andalso semis < 0 then NONE
                else SOME (mkIvl (n < 0, steps, semis))
              end
      end

  fun ivlQuality ({ steps, semis, ... } : ivl) =
    let val d = semis - majorSemis steps
    in
      if perfectClass steps then
        (if d = 0 then Perfect else if d > 0 then Augmented d else Diminished (~d))
      else if d = 0 then Maj
      else if d = ~1 then Min
      else if d > 0 then Augmented d
      else Diminished (~d - 1)
    end

  fun ivlNumber ({ neg, steps, ... } : ivl) = if neg then ~(steps + 1) else steps + 1
  fun ivlSemitones ({ neg, semis, ... } : ivl) = if neg then ~semis else semis
  fun ivlNegate ({ neg, steps, semis } : ivl) = mkIvl (not neg, steps, semis)

  fun intervalBetween (a, b) =
    let
      val ds = dpos b - dpos a
      val dm = toMidi b - toMidi a
    in
      if ds > 0 then mkIvl (false, ds, dm)
      else if ds < 0 then mkIvl (true, ~ds, ~dm)
      else if dm >= 0 then mkIvl (false, 0, dm)
      else mkIvl (true, 0, ~dm)
    end

  (* Bound on positions and MIDI numbers produced by transposeBy. Within it
     nothing in fromPos can leave a 32-bit int, and raising Overflow at the
     bound makes a runaway accumulation stop at the same step whatever the
     width of int. *)
  val spanLimit = 500000000

  fun transposeBy p ({ neg, steps, semis } : ivl) =
    let
      val pos = if neg then dpos p - steps else dpos p + steps
      val midi = if neg then toMidi p - semis else toMidi p + semis
      fun inside n = n >= ~spanLimit andalso n <= spanLimit
    in
      if inside pos andalso inside midi then fromPos (pos, midi) else raise Overflow
    end

  (* Take whole octaves off a compound interval. A perfect or diminished
     octave (or double octave, ...) comes down to the octave itself, since
     taking the last octave off would leave nothing or a diminished unison. *)
  fun ivlSimple ({ neg, steps, semis } : ivl) =
    let
      val k = steps div 7
      val s = steps mod 7
      val m = semis - 12 * k
    in
      if s = 0 andalso k > 0 andalso m <= 0 then mkIvl (neg, 7, m + 12)
      else mkIvl (neg, s, m)
    end

  (* the interval that completes the simple form to a perfect octave *)
  fun ivlInvert iv =
    let val { neg, steps, semis } = ivlSimple iv
    in mkIvl (neg, 7 - steps, 12 - semis) end

  fun repeatChar (c, n) = CharVector.tabulate (n, fn _ => c)

  fun ivlToString (iv as { neg, steps, ... } : ivl) =
    let
      val q =
        case ivlQuality iv of
            Perfect => "P"
          | Maj => "M"
          | Min => "m"
          | Augmented k => repeatChar (#"A", k)
          | Diminished k => repeatChar (#"d", k)
    in
      (if neg then "-" else "") ^ q ^ Int.toString (steps + 1)
    end

  (* count a run of one character at the front of a list *)
  fun countRun c cs =
    let
      fun go (x :: t, n) = if x = c then go (t, n + 1) else (n, x :: t)
        | go ([], n) = (n, [])
    in
      go (cs, 0)
    end

  (* a positive decimal number of at most six digits, no leading zero *)
  fun smallNumber ds =
    case ds of
        [] => NONE
      | #"0" :: _ => NONE
      | _ =>
          if List.length ds <= 6 andalso List.all Char.isDigit ds then
            SOME (List.foldl (fn (c, a) => a * 10 + (Char.ord c - Char.ord #"0")) 0 ds)
          else NONE

  fun ivlFromString s =
    let
      val (neg, body) =
        case String.explode s of
            #"-" :: t => (true, t)
          | cs => (false, cs)
      val parsed =
        case body of
            #"P" :: t => SOME (Perfect, t)
          | #"M" :: t => SOME (Maj, t)
          | #"m" :: t => SOME (Min, t)
          | #"A" :: _ => let val (k, t) = countRun #"A" body in SOME (Augmented k, t) end
          | #"d" :: _ => let val (k, t) = countRun #"d" body in SOME (Diminished k, t) end
          | _ => NONE
    in
      case parsed of
          NONE => NONE
        | SOME (q, ds) =>
            (case smallNumber ds of
                 NONE => NONE
               | SOME n => ivl (q, if neg then ~n else n))
    end

  (* ---- enharmonic respelling ---- *)

  fun respellSharp p = fromMidi (toMidi p)
  fun respellFlat p = fromMidiFlat (toMidi p)

  fun simplify (p : pitch) =
    if #acc p = 0 then p
    else if #acc p > 0 then respellSharp p
    else respellFlat p

  fun enharmonics p =
    let
      val m = toMidi p
      fun onLetter li =
        let
          (* the accidental this letter needs, modulo 12 *)
          val r = (m mod 12 - letterSemi li) mod 12
          val acc = if r <= 2 then SOME r else if r >= 10 then SOME (r - 12) else NONE
        in
          case acc of
              NONE => NONE
            | SOME a => SOME (mk (li, a, octaveOf (m, a + letterSemi li)))
        end
    in
      sortSmall (fn (a, b) => dpos a <= dpos b)
                (List.mapPartial onLetter [0, 1, 2, 3, 4, 5, 6])
    end

  (* A note f fifths above C (negative = below) is on letter 4*f mod 7 and
     carries (f + 1) div 7 sharps: F C G D A E B are f = ~1..5, F# is 6, Bb is
     ~2. A key with signature s owns f = s-1 .. s+5; the five remaining pitch
     classes are taken from the two fifths below (the lowered 7th and 3rd) and
     the three above (the raised 4th, 1st and 5th). *)
  fun clampSig s = if s < ~7 then ~7 else if s > 7 then 7 else s

  fun fromMidiInKey sg m =
    let
      val lo = clampSig sg - 3
      val f = lo + (7 * (m mod 12) - lo) mod 12
      val li = (4 * f) mod 7
      val acc = (f + 1) div 7
    in
      mk (li, acc, octaveOf (m, acc + letterSemi li))
    end

  (* whole octaves are added afterwards, so the sum cannot leave the int range *)
  fun transposeInKey sg p n =
    shiftOctaves (fromMidiInKey sg (toMidi p + n mod 12), n div 12)

  (* ---- chord vocabulary and identification ---- *)

  (* kind, long name, symbol suffix, pitch classes above the root as a 12-bit
     mask (bit i = i semitones). The masks repeat chordOffsets as constants on
     purpose: working them out at start-up makes MLton compile the older
     `chordName` about 10% slower, and working them out per call makes
     `identifyAll` several times slower. The tests identify a chord of every
     type, which fails if a mask is wrong. *)
  val chordInfo =
    [ (MajorTriad, "major", "", 0wx091)
    , (MinorTriad, "minor", "m", 0wx089)
    , (DimTriad, "diminished", "dim", 0wx049)
    , (AugTriad, "augmented", "aug", 0wx111)
    , (Maj7, "major7", "maj7", 0wx891)
    , (Min7, "minor7", "m7", 0wx489)
    , (Dom7, "dominant7", "7", 0wx491)
    , (Dim7, "diminished7", "dim7", 0wx249)
    , (HalfDim7, "half-diminished7", "m7b5", 0wx449)
    , (Sus2, "sus2", "sus2", 0wx085)
    , (Sus4, "sus4", "sus4", 0wx0A1)
    , (Maj6, "major6", "6", 0wx291)
    , (Min6, "minor6", "m6", 0wx289)
    , (MinMaj7, "minor-major7", "mmaj7", 0wx889)
    , (Aug7, "augmented7", "7#5", 0wx511)
    , (AugMaj7, "augmented-major7", "maj7#5", 0wx911)
    , (Dom9, "dominant9", "9", 0wx495)
    , (Maj9, "major9", "maj9", 0wx895)
    , (Min9, "minor9", "m9", 0wx48D)
    , (Dom11, "dominant11", "11", 0wx4B5)
    , (Min11, "minor11", "m11", 0wx4AD)
    , (Dom13, "dominant13", "13", 0wx695)
    , (Maj13, "major13", "maj13", 0wxA95)
    , (Add9, "add9", "add9", 0wx095)
    , (SixNine, "six-nine", "69", 0wx295)
    , (Dom7b5, "dominant7b5", "7b5", 0wx451)
    , (Dom7b9, "dominant7b9", "7b9", 0wx493)
    , (Dom7Sharp9, "dominant7#9", "7#9", 0wx499)
    , (Dom7Sharp11, "dominant7#11", "7#11", 0wx4D1)
    , (Power, "power", "5", 0wx081) ]

  val chordTypes = List.map #1 chordInfo

  fun chordInfoOf ct =
    case List.find (fn (k, _, _, _) => k = ct) chordInfo of
        SOME x => x
      | NONE => raise Fail "Music: chord type missing from table"

  fun chordTypeName ct = #2 (chordInfoOf ct)
  fun chordSuffix ct = #3 (chordInfoOf ct)

  (* pitch-class sets as 12-bit masks, bit i = pitch class i *)
  fun pcBit pc = Word.<< (0w1, Word.fromInt pc)
  fun maskOfOffsets offs =
    List.foldl (fn (n, m) => Word.orb (m, pcBit (n mod 12))) 0w0 offs
  fun maskOfPitches ps =
    List.foldl (fn (p, m) => Word.orb (m, pcBit (pitchClass p))) 0w0 ps
  fun hasPc (mask, pc) = Word.andb (mask, pcBit pc) <> 0w0
  (* the mask seen from pitch class r: bit i is set when (i + r) mod 12 was *)
  fun rotateMask (mask, r) =
    Word.andb (Word.orb (Word.>> (mask, Word.fromInt r),
                         Word.<< (mask, Word.fromInt (12 - r))), 0wxFFF)

  (* which chord tone lies pc semitones above the root, modulo octaves *)
  fun toneIndex (pc, offs) =
    let
      fun go (_, []) = 0
        | go (i, n :: t) = if n mod 12 = pc then i else go (i + 1, t)
    in
      go (0, offs)
    end

  (* the lowest-sounding note, the first listed one when several tie *)
  fun lowest (first, rest) =
    List.foldl (fn (p, b) => if toMidi p < toMidi b then p else b) first rest

  fun identifyAll notes =
    case notes of
        [] => []
      | first :: rest =>
          let
            val mask = maskOfPitches notes
            val bassPc = pitchClass (lowest (first, rest))
            fun readings r =
              if not (hasPc (mask, r)) then []
              else
                let val seen = rotateMask (mask, r)
                in
                  case List.find (fn (_, _, _, m) => m = seen) chordInfo of
                      NONE => []
                    | SOME (kind, _, _, _) =>
                        (case List.find (fn p => pitchClass p = r) notes of
                             NONE => []
                           | SOME root =>
                               [ { root = root, kind = kind,
                                   inversion = toneIndex ((bassPc - r) mod 12, chordOffsets kind) } ])
                end
            (* two readings never share an inversion number, so this order is
               total; the test suite goes through every set of pitch classes *)
            fun le (a : { root : pitch, kind : chordType, inversion : int },
                    b : { root : pitch, kind : chordType, inversion : int }) =
              #inversion a <= #inversion b
          in
            sortSmall le (List.concat (List.tabulate (12, readings)))
          end

  fun identify notes =
    case identifyAll notes of
        [] => NONE
      | x :: _ => SOME x

  (* ---- chord symbols ---- *)

  (* other spellings accepted by chordFromSymbol *)
  val suffixAliases =
    [ ("maj", MajorTriad), ("M", MajorTriad)
    , ("min", MinorTriad), ("-", MinorTriad)
    , ("+", AugTriad)
    , ("M7", Maj7), ("min7", Min7), ("-7", Min7)
    , ("min7b5", HalfDim7)
    , ("sus", Sus4)
    , ("maj6", Maj6), ("min6", Min6)
    , ("mMaj7", MinMaj7), ("mM7", MinMaj7), ("minmaj7", MinMaj7)
    , ("aug7", Aug7), ("+7", Aug7)
    , ("augmaj7", AugMaj7), ("+maj7", AugMaj7)
    , ("M9", Maj9), ("min9", Min9), ("min11", Min11), ("M13", Maj13)
    , ("6/9", SixNine) ]

  fun kindOfSuffix s =
    case List.find (fn (_, _, sym, _) => sym = s) chordInfo of
        SOME (k, _, _, _) => SOME k
      | NONE =>
          (case List.find (fn (a, _) => a = s) suffixAliases of
               SOME (_, k) => SOME k
             | NONE => NONE)

  (* signed count of a leading run of # and b *)
  fun readAccidentals cs =
    let
      fun go (#"#" :: r, a) = go (r, a + 1)
        | go (#"b" :: r, a) = go (r, a - 1)
        | go (r, a) = (a, r)
    in
      go (cs, 0)
    end

  fun accidentalOk a = a >= ~fieldLimit andalso a <= fieldLimit

  (* a letter and accidentals, nothing else *)
  fun parseClass cs =
    case cs of
        [] => NONE
      | l :: t =>
          (case letterIndex l of
               NONE => NONE
             | SOME li =>
                 (case readAccidentals t of
                      (a, []) => if accidentalOk a then SOME (li, a) else NONE
                    | _ => NONE))

  fun parsePitchClass s =
    case parseClass (String.explode s) of
        SOME (li, a) => SOME (letterChar li, a)
      | NONE => NONE

  fun chordFromSymbol oct s =
    if oct < ~fieldLimit orelse oct > fieldLimit then NONE
    else
      case String.explode s of
          [] => NONE
        | l :: t =>
            (case letterIndex l of
                 NONE => NONE
               | SOME li =>
                   let
                     val (acc, restChars) = readAccidentals t
                     val root = mk (li, acc, oct)
                     val rest = String.implode restChars
                     fun withBass (kind, (bl, ba)) =
                       let
                         val notes = chord root kind
                         val off = letterSemi bl + ba
                         val bpc = off mod 12
                         (* the bass as written, at the MIDI number of a chord
                            tone, or less than an octave below the root *)
                         fun at p = mk (bl, ba, octaveOf (toMidi p, off))
                         fun under () = mk (bl, ba, octaveOf (toMidi root - 1, off))
                         fun find (_, []) = NONE
                           | find (i, p :: ps) =
                               if pitchClass p = bpc then SOME (i, p) else find (i + 1, ps)
                       in
                         case find (0, notes) of
                             NONE => under () :: notes
                           | SOME (0, _) => notes
                           | SOME (k, p) =>
                               if interval (root, p) < 12 then at p :: List.tl (invert notes k)
                               else
                                 (* A ninth, eleventh or thirteenth: turning the
                                    chord over would leave the root below it, so
                                    it moves from the top to below the root. *)
                                 under () :: (List.take (notes, k) @ List.drop (notes, k + 1))
                       end
                   in
                     if not (accidentalOk acc) then NONE
                     else case kindOfSuffix rest of
                         SOME kind => SOME (chord root kind)
                       | NONE =>
                           let
                             val (front, bassPart) =
                               Substring.splitr (fn c => c <> #"/") (Substring.full rest)
                             val n = Substring.size front
                           in
                             if n = 0 then NONE
                             else
                               case ( kindOfSuffix (Substring.string (Substring.trimr 1 front))
                                    , parseClass (Substring.explode bassPart) ) of
                                   (SOME kind, SOME bass) => SOME (withBass (kind, bass))
                                 | _ => NONE
                           end
                   end)

  fun chordSymbol notes =
    case notes of
        [] => NONE
      | first :: rest =>
          let
            val bass = lowest (first, rest)
          in
            case identify notes of
                SOME { root, kind, inversion } =>
                  SOME (pitchClassName root ^ chordSuffix kind
                        ^ (if inversion = 0 then "" else "/" ^ pitchClassName bass))
              | NONE =>
                  (* a known chord over a bass note that is not part of it *)
                  let
                    val bpc = pitchClass bass
                    val upper = List.filter (fn p => pitchClass p <> bpc) notes
                  in
                    case identify upper of
                        SOME { root, kind, ... } =>
                          SOME (pitchClassName root ^ chordSuffix kind
                                ^ "/" ^ pitchClassName bass)
                      | NONE => NONE
                  end
          end

  (* ---- scale vocabulary and queries ---- *)

  (* type, name, mask as in chordInfo *)
  val scaleInfo =
    [ (Major, "major", 0wxAB5), (NaturalMinor, "natural minor", 0wx5AD)
    , (HarmonicMinor, "harmonic minor", 0wx9AD), (MelodicMinor, "melodic minor", 0wxAAD)
    , (Ionian, "ionian", 0wxAB5), (Dorian, "dorian", 0wx6AD), (Phrygian, "phrygian", 0wx5AB)
    , (Lydian, "lydian", 0wxAD5), (Mixolydian, "mixolydian", 0wx6B5), (Aeolian, "aeolian", 0wx5AD)
    , (Locrian, "locrian", 0wx56B)
    , (MajorPentatonic, "major pentatonic", 0wx295), (MinorPentatonic, "minor pentatonic", 0wx4A9)
    , (Chromatic, "chromatic", 0wxFFF), (WholeTone, "whole tone", 0wx555)
    , (Blues, "blues", 0wx4E9), (HarmonicMajor, "harmonic major", 0wx9B5), (Altered, "altered", 0wx55B)
    , (LydianDominant, "lydian dominant", 0wx6D5), (PhrygianDominant, "phrygian dominant", 0wx5B3)
    , (HungarianMinor, "hungarian minor", 0wx9CD)
    , (DiminishedWholeHalf, "diminished whole-half", 0wxB6D)
    , (DiminishedHalfWhole, "diminished half-whole", 0wx6DB)
    , (BebopDominant, "bebop dominant", 0wxEB5), (BebopMajor, "bebop major", 0wxBB5) ]

  val scaleTypes = List.map #1 scaleInfo

  fun scaleTypeName st =
    case List.find (fn (k, _, _) => k = st) scaleInfo of
        SOME (_, name, _) => name
      | NONE => raise Fail "Music: scale type missing from table"

  fun scaleDegree root st n =
    let
      val sc = Vector.fromList (scale root st)
      val len = Vector.length sc
      (* not (n - 1) div len: n - 1 does not exist for the smallest int *)
      val q = n div len
      val r = n mod len
    in
      if r = 0 then shiftOctaves (Vector.sub (sc, len - 1), q - 1)
      else shiftOctaves (Vector.sub (sc, r - 1), q)
    end

  (* more octaves than any use could want, yet few enough for the number of
     notes to fit an int and the list to fit in memory *)
  val maxRange = 1000000

  fun scaleRange root st n =
    if n <= 0 then [root]
    else if n > maxRange then raise Size
    else
      let
        val sc = Vector.fromList (scale root st)
        val len = Vector.length sc
      in
        List.tabulate (n * len + 1,
                       fn i => shiftOctaves (Vector.sub (sc, i mod len), i div len))
      end

  fun scaleContains root st p =
    hasPc (maskOfOffsets (scaleOffsets st), (pitchClass p - pitchClass root) mod 12)

  fun identifyScale notes =
    let
      val mask = maskOfPitches notes
      (* one candidate tonic per pitch class, in order of first appearance *)
      fun tonics ([], _, acc) = List.rev acc
        | tonics (p :: t, seen, acc) =
            let val pc = pitchClass p
            in
              if hasPc (seen, pc) then tonics (t, seen, acc)
              else tonics (t, Word.orb (seen, pcBit pc), p :: acc)
            end
      fun readings p =
        let val seen = rotateMask (mask, pitchClass p)
        in
          List.mapPartial (fn (k, _, m) => if m = seen then SOME (p, k) else NONE) scaleInfo
        end
    in
      List.concat (List.map readings (tonics (notes, 0w0, [])))
    end

  (* chords built on each degree of a seven-note scale by taking every other
     scale note; [] for scales of any other size *)
  fun scaleStack size root st =
    let
      val sc = Vector.fromList (scale root st)
      fun note j = shiftOctaves (Vector.sub (sc, j mod 7), j div 7)
    in
      if Vector.length sc <> 7 then []
      else List.tabulate (7, fn d => List.tabulate (size, fn i => note (d + 2 * i)))
    end

  fun scaleTriads root st = scaleStack 3 root st
  fun scaleSevenths root st = scaleStack 4 root st

  (* ---- major and minor keys ---- *)

  datatype mode = MajorKey | MinorKey

  fun keyScaleType MajorKey = Major
    | keyScaleType MinorKey = NaturalMinor

  (* a minor key shares the signature of the major key three fifths below it *)
  fun keySignatureOf (tonic, MajorKey) = keySignature tonic
    | keySignatureOf (tonic, MinorKey) = keySignature tonic - 3

  fun keyFromSignature sg md =
    if sg < ~7 orelse sg > 7 then NONE
    else
      let
        val f = case md of MajorKey => sg | MinorKey => sg + 3
      in
        SOME (mk ((4 * f) mod 7, (f + 1) div 7, 4))
      end

  val sharpOrder = ["F", "C", "G", "D", "A", "E", "B"]
  val flatOrder = ["B", "E", "A", "D", "G", "C", "F"]

  fun keyAccidentals sg =
    let
      val s = if sg < ~14 then ~14 else if sg > 14 then 14 else sg
      val (n, names, mark) =
        if s >= 0 then (s, sharpOrder, #"#") else (~s, flatOrder, #"b")
      (* the i-th letter in the order gains one mark for every full turn *)
      fun go (_, []) = []
        | go (i, nm :: t) =
            let val count = (n - i + 6) div 7
            in
              if count <= 0 then []
              else (nm ^ repeatChar (mark, count)) :: go (i + 1, t)
            end
    in
      go (0, names)
    end

  fun parallelKey (tonic : pitch, MajorKey) = (tonic, MinorKey)
    | parallelKey (tonic, MinorKey) = (tonic, MajorKey)

  fun relativeKey (tonic, MajorKey) = (relativeMinor tonic, MinorKey)
    | relativeKey (tonic, MinorKey) = (relativeMajor tonic, MajorKey)

  fun keyScale (tonic, md) = scale tonic (keyScaleType md)
  fun diatonicTriads (tonic, md) = scaleTriads tonic (keyScaleType md)
  fun diatonicSevenths (tonic, md) = scaleSevenths tonic (keyScaleType md)

  fun degreeOf (tonic, md) p =
    let
      val pc = pitchClass p
      fun find (_, []) = NONE
        | find (i, q :: t) = if pitchClass q = pc then SOME i else find (i + 1, t)
    in
      find (1, keyScale (tonic, md))
    end

  (* ---- frequency tools ---- *)

  fun freqEqualAt a4 p = a4 * Math.pow (2.0, (Real.fromInt (toMidi p) - 69.0) / 12.0)
  (* subtracting as reals is exact here and, unlike m - 69, never overflows *)
  fun midiToFreq m = 440.0 * Math.pow (2.0, (Real.fromInt m - 69.0) / 12.0)

  fun fromFrequencyAt a4 f =
    if Real.isFinite f andalso Real.isFinite a4 andalso f > 0.0 andalso a4 > 0.0 then
      let
        (* two logarithms, not the logarithm of a quotient: the quotient of
           two finite reals can overflow or vanish *)
        val x = 69.0 + 12.0 * ((Math.ln f - Math.ln a4) / Math.ln 2.0)
        val m = Real.floor (x + 0.5)
      in
        SOME (fromMidi m, 100.0 * (x - Real.fromInt m))
      end
    else NONE

  fun fromFrequency f = fromFrequencyAt 440.0 f

  fun gcd (a, 0) = a
    | gcd (a, b) = gcd (b, a mod b)

  fun justRatio tonic p =
    let
      val semis = toMidi p - toMidi tonic
      val oct = semis div 12
      val step = semis mod 12
      val n = Vector.sub (justNum, step)
      val d = Vector.sub (justDen, step)
      fun pow2 0 = 1
        | pow2 k = 2 * pow2 (k - 1)
      (* raised on purpose on both compilers: beyond 24 octaves the ratio no
         longer fits a 32-bit int *)
      val () = if oct > 24 orelse oct < ~24 then raise Overflow else ()
      val (n', d') = if oct >= 0 then (n * pow2 oct, d) else (n, d * pow2 (~oct))
      val g = gcd (n', d')
    in
      (n' div g, d' div g)
    end

  fun centsOfRatio (n, d) =
    if n <= 0 orelse d <= 0 then 0.0 / 0.0
    else 1200.0 * ((Math.ln (Real.fromInt n) - Math.ln (Real.fromInt d)) / Math.ln 2.0)

  fun centsBetweenExact a b = 100.0 * (Real.fromInt (toMidi b) - Real.fromInt (toMidi a))
end
