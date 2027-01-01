(* music.sig

   Music theory in pure Standard ML: pitches in scientific pitch notation,
   MIDI conversion, equal-tempered and just frequencies, intervals, scales,
   chords, and key signatures.

   A `pitch` is a spelled note: a letter (C..B), a signed accidental
   (positive = sharps, negative = flats, so +2 is a double-sharp), and an
   octave in scientific pitch notation where middle C is `C4` = MIDI 60 and
   A4 = MIDI 69. Spelling is preserved through parsing/printing (`Bb5` stays
   `Bb5`, not `A#5`).

   No FFI, threads, clock or randomness: the same inputs always produce the
   same outputs under MLton and Poly/ML. Real-valued results (frequencies,
   cents) are equal-temperament with A4 = 440 Hz (12-TET); compare them with
   an epsilon, never `=`. *)

signature MUSIC =
sig
  type pitch

  (* ---- construction / parsing / naming ---- *)
  (* parse scientific pitch notation: "C4", "F#3", "Bb5", "C-1", "Dbb0".
     NONE if malformed or the octave has more than three significant digits.
     The octave's minus sign may also be written `~` ("C~1"). Sharps and flats
     may be mixed and cancel ("C#b4" is C4), and leading zeros are allowed. *)
  val parseNote      : string -> pitch option
  val noteName       : pitch -> string      (* e.g. "F#3" (round-trips parseNote) *)
  val pitchClassName : pitch -> string      (* name without octave, e.g. "F#" *)
  val toMidi         : pitch -> int          (* C4 = 60, A4 = 69 *)
  val fromMidi       : int -> pitch          (* canonical sharp spelling *)
  val pitchClass     : pitch -> int          (* 0..11, C = 0 *)
  val octave         : pitch -> int

  (* ---- frequencies (A4 = 440 Hz) ---- *)
  val frequency    : pitch -> real           (* = freqEqual *)
  val freqEqual    : pitch -> real           (* 12-TET equal temperament *)
  val freqJust     : pitch -> pitch -> real  (* freqJust tonic p: 5-limit just *)
  val centsBetween : pitch -> pitch -> real  (* cents from first to second *)

  (* ---- intervals ---- *)
  val interval   : pitch * pitch -> int      (* signed semitones, second - first *)
  (* up by n semitones. The result is always the sharp spelling of the new
     MIDI number: the input spelling is discarded even for n = 0, so
     `transpose Bb4 0` is A#4. Use `transposeBy` or `transposeInKey` to keep
     control of the spelling. *)
  val transpose  : pitch -> int -> pitch
  val octaveUp   : pitch -> pitch            (* +1 octave, keeps spelling *)
  val octaveDown : pitch -> pitch

  (* named interval sizes, in semitones *)
  val unison         : int
  val minorSecond    : int
  val majorSecond    : int
  val minorThird     : int
  val majorThird     : int
  val perfectFourth  : int
  val tritone        : int
  val perfectFifth   : int
  val minorSixth     : int
  val majorSixth     : int
  val minorSeventh   : int
  val majorSeventh   : int
  val octaveInterval : int

  (* ---- scales ---- *)
  datatype scaleType =
      Major | NaturalMinor | HarmonicMinor | MelodicMinor
    | Ionian | Dorian | Phrygian | Lydian | Mixolydian | Aeolian | Locrian
    | MajorPentatonic | MinorPentatonic | Chromatic | WholeTone
    | Blues | HarmonicMajor | Altered | LydianDominant | PhrygianDominant
    | HungarianMinor | DiminishedWholeHalf | DiminishedHalfWhole
    | BebopDominant | BebopMajor
  (* one octave of the scale (no repeated top note); diatonic scales are
     spelled with consecutive letters (so F major contains Bb, not A#), and
     pentatonic scales on the matching letters (Bb C D F G). Chromatic and
     WholeTone keep the root as given and spell the other notes in flats when
     the root is flat, in sharps otherwise.

     `MelodicMinor` is the ascending form only (raised 6th and 7th); the
     descending form is `NaturalMinor`. `Altered` is spelled on seven letters
     (C Db Eb Fb Gb Ab Bb). The six and eight note scales use one letter
     twice: `Blues` has the flat and the natural fifth (C Eb F Gb G Bb),
     `DiminishedWholeHalf` is C D Eb F Gb Ab A B, `DiminishedHalfWhole` is
     C Db Eb E F# G A Bb, `BebopDominant` is C D E F G A Bb B and `BebopMajor`
     is C D E F G Ab A B. The note `BebopMajor` adds to the major scale is
     spelled as a lowered sixth by convention here; G# is also in use. *)
  val scale : pitch -> scaleType -> pitch list

  (* ---- chords ---- *)
  datatype chordType =
      MajorTriad | MinorTriad | DimTriad | AugTriad
    | Maj7 | Min7 | Dom7 | Dim7 | HalfDim7
    | Sus2 | Sus4 | Maj6 | Min6 | MinMaj7 | Aug7 | AugMaj7
    | Dom9 | Maj9 | Min9 | Dom11 | Min11 | Dom13 | Maj13
    | Add9 | SixNine | Dom7b5 | Dom7b9 | Dom7Sharp9 | Dom7Sharp11 | Power
  (* root-position chord, each note spelled on the letter its name implies:
     thirds, fifths and sevenths two letters apart, a suspended fourth three
     letters above the root, a sixth five, a ninth eight, an eleventh ten and
     a thirteenth twelve (so notes above the seventh lie in the next octave).
     `Dom11` and `Min11` contain every third up to the eleventh, so `Dom11`
     keeps the major third that players often leave out; `Dom13` and
     `Maj13` leave the eleventh out; `Aug7` is the dominant seventh with a
     raised fifth (C7#5); `Power` is root and fifth only. *)
  val chord     : pitch -> chordType -> pitch list
  (* invert ns k: move the bottom k notes up an octave. k is taken modulo the
     number of notes, so `invert triad 3` is the root position again and not
     the same chord an octave higher. *)
  val invert    : pitch list -> int -> pitch list
  (* identify a chord (any inversion) by name, e.g. SOME "C major". Only the
     first nine chord types are recognised, and the first listed note that
     fits as a root names the chord: the symmetric chords (diminished
     sevenths, augmented triads) are therefore named after their first note.
     `identify` below knows every chord type and reports the inversion. *)
  val chordName : pitch list -> string option

  (* ---- keys ---- *)
  (* major-key signature: +n sharps, or -n flats (C major = 0). Tonics of
     theoretical keys give values outside -7..7 (G# major is 8, Fb major is
     -8). *)
  val keySignature   : pitch -> int
  val relativeMinor  : pitch -> pitch        (* down a minor third *)
  val relativeMajor  : pitch -> pitch        (* up a minor third *)
  (* twelve pitches ascending by perfect fifths starting from the argument, each
     spelled as the tonic of a major key with at most six sharps or flats (C G D
     A E B F# Db Ab Eb Bb F). They span over six octaves: from C4 the last one
     is MIDI 137, above the MIDI range. *)
  val circleOfFifths : pitch -> pitch list

  (* ================= additions ================= *)

  (* Extreme arguments. The functions below accept every int that fits 32 bits
     and behave the same under MLton (32-bit int) and Poly/ML for pitches whose
     accidental and octave lie in -999..999, the range of `make`. Only three
     raise: `transposeBy` and `justRatio` Overflow, `scaleRange` Size, each
     where its comment says. A huge argument can give a pitch whose MIDI number
     does not fit a 32-bit int; the pitch is right, but `toMidi` of it raises
     Overflow under MLton. *)

  (* ---- building, inspecting and comparing pitches ---- *)
  (* `make {letter = #"B", accidental = ~1, octave = 4}` is Bb4. NONE unless
     the letter is one of A..G (upper case) and the accidental and the octave
     both lie in -999..999. *)
  val make       : { letter : char, accidental : int, octave : int } -> pitch option
  val letter     : pitch -> char             (* #"A" .. #"G" *)
  val accidental : pitch -> int              (* sharps positive, flats negative *)
  (* same spelling: letter, accidental and octave all equal *)
  val eq         : pitch * pitch -> bool
  (* same MIDI number, whatever the spelling (C#4 and Db4, B#3 and C4) *)
  val enharmonic : pitch * pitch -> bool
  (* a total order: by MIDI number, then by letter position, so enharmonic
     spellings run B#3 < C4 < Dbb4. EQUAL exactly when `eq` holds. *)
  val compare    : pitch * pitch -> order
  val inMidiRange : pitch -> bool            (* MIDI number in 0..127 *)
  val toMidiOpt   : pitch -> int option      (* NONE outside 0..127 *)

  (* ---- spelled intervals ---- *)
  (* An interval with a quality and a number, as in "minor third". The number
     is signed and never zero: 3 is a third up, ~3 a third down, 9 a ninth.
     `Augmented 2` is doubly augmented, `Diminished 2` doubly diminished. *)
  datatype quality = Perfect | Maj | Min | Augmented of int | Diminished of int
  eqtype ivl
  (* NONE when the number is zero, when the quality does not fit the number
     (unisons, fourths, fifths and their octaves are Perfect, never Maj or
     Min; the others the reverse), when an augmentation count is below 1, for
     a diminished unison, or when the number or a count is beyond 100000.
     A descending perfect unison is the same interval as the ascending one. *)
  val ivl          : quality * int -> ivl option
  val ivlQuality   : ivl -> quality
  val ivlNumber    : ivl -> int              (* signed, never 0 *)
  val ivlSemitones : ivl -> int              (* signed; a d2 is 0, a -M3 is ~4 *)
  val ivlNegate    : ivl -> ivl              (* same size, other direction *)
  (* The interval from the first pitch to the second, counted by letter names:
     C4 to E4 is M3, C4 to Fb4 is d4, E4 to C4 is -M3. Two pitches on the same
     letter and octave are an augmented unison, downward when the second is
     lower (C#4 to C4 is -A1). `ivlSemitones (intervalBetween (a, b))` always
     equals `interval (a, b)`. *)
  val intervalBetween : pitch * pitch -> ivl
  (* Move a pitch by an interval, keeping the letter arithmetic: Bb4 up a M3
     is D5, C4 up an A4 is F#4 and up a d5 is Gb4.
     `transposeBy a (intervalBetween (a, b))` is always b. Raises Overflow when
     the result is more than 500,000,000 semitones from MIDI number 0 or more
     than 500,000,000 letters from C0, which takes a long run of huge
     intervals to reach. *)
  val transposeBy  : pitch -> ivl -> pitch
  (* Take whole octaves off a compound interval: M9 gives M2, P12 gives P5.
     A perfect or diminished octave or multiple octave gives the octave
     itself (P15 gives P8), an augmented one gives an augmented unison. *)
  val ivlSimple    : ivl -> ivl
  (* What completes the simple form to a perfect octave in the same
     direction: M3 gives m6, A4 gives d5, P1 gives P8, M9 gives m7. A perfect
     unison has no direction, so its inversion is always the upward P8. *)
  val ivlInvert    : ivl -> ivl
  (* "P5", "M3", "m3", "A4", "d5", "AA4", "dd7", "M9", "-M2". *)
  val ivlToString  : ivl -> string
  (* The inverse of ivlToString for everything `ivl` accepts; the number has
     at most six digits and no leading zero. NONE for anything else. *)
  val ivlFromString : string -> ivl option

  (* ---- enharmonic respelling ---- *)
  (* Every result below has the MIDI number of its input. *)
  val fromMidiFlat : int -> pitch            (* like fromMidi, black keys as flats *)
  val respellSharp : pitch -> pitch          (* Db4 to C#4, Fb4 to E4 *)
  val respellFlat  : pitch -> pitch          (* C#4 to Db4, B#3 to C4 *)
  (* The simplest name: a natural stays as it is, a sharpened note becomes
     `respellSharp`, a flattened one `respellFlat`, so the result has at most
     one accidental (Dbb4 and B#3 give C4, Cb4 gives B3, F##4 gives G4). *)
  val simplify     : pitch -> pitch
  (* Every spelling of the same MIDI number with at most two sharps or two
     flats, lowest letter position first: for C4 they are B#3, C4, Dbb4. *)
  val enharmonics  : pitch -> pitch list
  (* `fromMidiInKey sig m` spells MIDI number m for the key with the given
     signature (as `keySignature` counts it; values beyond -7..7 are taken as
     -7 or 7). Notes of the key get their name in the key; of the other five,
     the lowered 3rd and 7th are spelled as flats of the key and the raised
     1st, 4th and 5th as sharps: in C major Eb Bb F# C# G#, in Eb major
     Gb Db A E B. That choice is a convention: it takes the nearest notes on
     the circle of fifths, and never gives a lowered 2nd or 6th (Db or Ab in
     C major), nor looks at where a melody is going. *)
  val fromMidiInKey  : int -> int -> pitch
  (* `transposeInKey sig p n` is `fromMidiInKey sig (toMidi p + n)`, also when
     that sum would not fit an int. *)
  val transposeInKey : int -> pitch -> int -> pitch

  (* ---- chord vocabulary and identification ---- *)
  val chordTypes    : chordType list         (* every chord type, in order *)
  (* "major", "minor", "diminished", "augmented", "major7", "minor7",
     "dominant7", "diminished7", "half-diminished7" (the words `chordName`
     uses), then "sus2", "sus4", "major6", "minor6", "minor-major7",
     "augmented7", "augmented-major7", "dominant9", "major9", "minor9",
     "dominant11", "minor11", "dominant13", "major13", "add9", "six-nine",
     "dominant7b5", "dominant7b9", "dominant7#9", "dominant7#11", "power". *)
  val chordTypeName : chordType -> string
  (* Every chord whose pitch classes are exactly those of the notes (octaves
     and doublings do not matter). `root` is the first listed note with the
     root's pitch class; `inversion` says which chord tone is the lowest
     sounding note: 0 the root, 1 the next note of `chord root kind`, and so
     on. Readings are ordered by inversion, so a reading whose root is in the
     bass comes first: C E G A is C major6 before A minor7 in first inversion.
     No two readings of the same notes have the same inversion. Symmetric
     chords have one reading per note. [] when nothing fits. *)
  val identifyAll : pitch list
                    -> { root : pitch, kind : chordType, inversion : int } list
  (* the first reading of identifyAll *)
  val identify    : pitch list
                    -> { root : pitch, kind : chordType, inversion : int } option

  (* ---- chord symbols ---- *)
  (* `chordFromSymbol octave symbol` builds the chord with its root in the
     given octave (-999..999). A symbol is a root (letter, then any sharps and
     flats), a suffix and an optional "/" and bass note name:
       ""  m  dim  aug  maj7  m7  7  dim7  m7b5  sus2  sus4  6  m6  mmaj7
       7#5  maj7#5  9  maj9  m9  11  m11  13  maj13  add9  69  7b5  7b9
       7#9  7#11  5
     in the order of `chordTypes`; also accepted are maj M min - + M7 min7 -7
     min7b5 sus maj6 min6 mMaj7 mM7 minmaj7 aug7 +7 augmaj7 +maj7 M9 min9
     min11 M13 6/9. Sharps and flats right after the root letter belong to the
     root, so "Cb5" is a Cb power chord; the root and the bass may each have a
     net accidental of -999..999, as in `make`.

     The bass is always the lowest note, spelled as written. Whether it is a
     chord tone is decided by pitch class, whatever its name. The third, fifth,
     sixth or seventh in the bass gives `invert` of the chord ("C/E" is
     E4 G4 C5, "C/Fb" is Fb4 G4 C5). A ninth, eleventh or thirteenth moves from
     the top to below the root ("C9/D" is D3 C4 E4 G4 Bb4), and a note that is
     not in the chord is added there ("C/F#" is F#3 C4 E4 G4). The root in the
     bass changes nothing and keeps the root's name: "C/C" and "C/B#" are "C".
     NONE for anything else. *)
  val chordFromSymbol : int -> string -> pitch list option
  (* The symbol of the first `identify` reading, with "/bass" when the root
     is not the lowest note: "Cmaj7", "F#m7b5", "C/E". When the notes as a
     whole fit no chord but the notes above the bass do, that chord over the
     bass ("C/F#"). `chordSymbol (valOf (chordFromSymbol 4 s))` is SOME s for
     every root followed by a suffix from the first list above.

     With "/bass" the symbol that comes back names the same pitch classes over
     the same bass, and is s itself when the notes have no other reading (and
     the bass is not the root). When they have one, the notes cannot tell which
     was meant and the first reading is printed: "Cm7/Eb" comes back as
     "Eb6", "C/D" as "Cadd9/D", "Cdim7/Eb" as "Ebdim7". *)
  val chordSymbol : pitch list -> string option
  (* a letter and accidentals without an octave: "F#" is (#"F", 1). NONE for
     anything else, or when the net accidental is outside -999..999. *)
  val parsePitchClass : string -> (char * int) option

  (* ---- scale vocabulary and queries ---- *)
  val scaleTypes    : scaleType list         (* every scale type, in order *)
  (* lower-case English: "major", "natural minor", "harmonic minor",
     "major pentatonic", "whole tone", "lydian dominant",
     "diminished whole-half", "bebop major", ... *)
  val scaleTypeName : scaleType -> string
  (* `scaleDegree root st n`: degree 1 is the root, degrees past the size of
     the scale continue into the next octave (degree 8 of a major scale is
     the root an octave up), 0 and below go down. Any int will do. *)
  val scaleDegree   : pitch -> scaleType -> int -> pitch
  (* n octaves of the scale, ending on the top tonic (7n + 1 notes for a
     seven-note scale); just the root for n <= 0. Raises Size for more than
     1,000,000 octaves. *)
  val scaleRange    : pitch -> scaleType -> int -> pitch list
  (* does the scale contain the note's pitch class (any octave, any spelling) *)
  val scaleContains : pitch -> scaleType -> pitch -> bool
  (* Every (tonic, scale type) whose pitch classes are exactly those of the
     notes. Tonics are tried in the order their pitch classes first appear in
     the list, scale types in the order of `scaleTypes`, so C D E F G A B
     gives (C, Major), (C, Ionian), (D, Dorian), ... *)
  val identifyScale : pitch list -> (pitch * scaleType) list
  (* The seven chords made of every other note of a seven-note scale, one on
     each degree, as three-note and four-note chords; [] for scales with
     another number of notes. *)
  val scaleTriads   : pitch -> scaleType -> pitch list list
  val scaleSevenths : pitch -> scaleType -> pitch list list

  (* ---- major and minor keys ---- *)
  datatype mode = MajorKey | MinorKey
  (* signature of a key: `keySignature` for a major key; a minor key has the
     signature of its relative major (A minor 0, C minor -3). *)
  val keySignatureOf   : pitch * mode -> int
  (* the tonic, in octave 4, of the key with that signature; NONE outside
     -7..7. `keyFromSignature ~3 MinorKey` is C4. *)
  val keyFromSignature : int -> mode -> pitch option
  (* The accidentals of a signature in the order they are written:
     2 gives ["F#", "C#"], -3 gives ["Bb", "Eb", "Ab"]. From 8 to 14 the first
     names become double sharps (8 gives "F##" then six sharps), likewise
     double flats from -8; values beyond -14..14 are taken as -14 or 14. *)
  val keyAccidentals   : int -> string list
  val parallelKey      : pitch * mode -> pitch * mode  (* same tonic, other mode *)
  val relativeKey      : pitch * mode -> pitch * mode  (* same signature, other mode *)
  (* the major scale or the natural minor scale on the tonic *)
  val keyScale         : pitch * mode -> pitch list
  (* `scaleTriads` and `scaleSevenths` of `keyScale`. A minor key uses the
     natural minor scale; for the chords of the harmonic minor call
     `scaleTriads tonic HarmonicMinor`. *)
  val diatonicTriads   : pitch * mode -> pitch list list
  val diatonicSevenths : pitch * mode -> pitch list list
  (* the scale degree 1..7 the note falls on, by pitch class; NONE when the
     note is not in the key *)
  val degreeOf         : pitch * mode -> pitch -> int option

  (* ---- frequency tools ---- *)
  (* equal temperament with A4 at the given frequency: `freqEqualAt 440.0` is
     `freqEqual` *)
  val freqEqualAt : real -> pitch -> real
  val midiToFreq  : int -> real              (* A4 = 440 Hz *)
  (* The nearest equal-tempered pitch (sharp spelling) and how many cents the
     frequency lies above it, from -50.0 up to but not including 50.0. NONE
     for zero, negative, infinite and NaN input. The pitch can lie outside the
     MIDI range; check with `inMidiRange`. *)
  val fromFrequency   : real -> (pitch * real) option
  (* the same with a reference frequency for A4 first; NONE too when the
     reference is not a positive finite number *)
  val fromFrequencyAt : real -> real -> (pitch * real) option
  (* `justRatio tonic p`: the 5-limit ratio `freqJust` uses, in lowest terms:
     a fifth above is (3, 2), a fourth below (3, 4), a major tenth (5, 2).
     Raises Overflow when the pitches are more than 24 octaves apart. *)
  val justRatio     : pitch -> pitch -> int * int
  (* 1200 * log2 (n / d); NaN when either number is not positive *)
  val centsOfRatio  : int * int -> real
  (* `centsBetween` without logarithms: exactly 100.0 times the number of
     semitones from the first pitch to the second *)
  val centsBetweenExact : pitch -> pitch -> real
end
