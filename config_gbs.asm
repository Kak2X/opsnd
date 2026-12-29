; ================ Configuration ================
DEF MODE_MBC5     EQU 0 ; Use MBC5-style bankswitching. The driver still must be located within MBC1 range.
DEF VIBRATO_NOTE  EQU 0 ; Reset the vibrato timer only on new notes
DEF LOOP1_CHECK   EQU 0 ; Compatibility with bad conditional loop counts
DEF TRIM_UNMAPPED EQU 0 ; Remove functionality not usable by the TrackerBoy converter
DEF SLOT_ALL      EQU 0 ; Disable the slot range check when starting a new song, only use if all slots are filled ($81-$FF)
DEF SOUNDBANK_1ST EQU 1 ; First bank containing the sound driver
DEF GBS_MODE      EQU 1
DEF GBS_TITLE     EQUS "One Piece: Yume no Luffy Kaizoku"
DEF GBS_AUTHOR    EQUS "Norihiko Togashi"
DEF GBS_COPYRIGHT EQUS "2001 Banpresto"
INCLUDE "main.asm"