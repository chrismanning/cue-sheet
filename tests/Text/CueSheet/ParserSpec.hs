{-# LANGUAGE OverloadedStrings #-}

module Text.CueSheet.ParserSpec (spec) where

import Control.Monad.Catch
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Data.List.NonEmpty qualified as NE
import Test.Hspec
import Test.Hspec.Megaparsec
import Text.Megaparsec

import Text.CueSheet.Parser
import Text.CueSheet.Types

spec :: Spec
spec =
  describe "parseCueSheet" $ do
    it "correctly deals with whitespace" $ do
      bs <- B.readFile "cue-sheet-samples/parser-whitespace.cue"
      sheet <- testSheet
      parseCueSheet "" bs `shouldParse` sheet
    it "parses commands case-insensitively" $ do
      bs <- B.readFile "cue-sheet-samples/parser-case-insensitivity.cue"
      sheet <- testSheet
      parseCueSheet "" bs `shouldParse` sheet
    it "handles comments properly" $ do
      bs <- B.readFile "cue-sheet-samples/parser-comments.cue"
      sheet <- testSheet
      parseCueSheet "" bs `shouldParse` sheet
    it "keeps unquoted REM values up to the end of the line" $ do
      let bs =
            "REM DATE 1970 / 2009  \r\n\
            \REM COMMENT ExactAudioCopy v1.1\t\r\n\
            \FILE album.wav WAVE\r\n\
            \  TRACK 01 AUDIO\r\n\
            \    REM COMMENT \" second  comment \"\r\n\
            \    INDEX 01 00:00:00\r\n"
      sheet <- singleTrackSheet "album.wav" Wave CueTrackAudio
      date <- mkCueText "DATE"
      comment <- mkCueText "COMMENT"
      years <- mkCueText "1970 / 2009"
      version <- mkCueText "ExactAudioCopy v1.1"
      quoted <- mkCueText " second  comment "
      parseCueSheet "" bs
        `shouldParse` sheet{cueRem = [(date, years), (comment, version), (comment, quoted)]}
    it "still rejects malformed quoted REM values" $ do
      let rest = "\nFILE album.wav WAVE\n  TRACK 01 AUDIO\n    INDEX 01 00:00:00\n"
      parseCueSheet "" ("REM COMMENT \"unfinished" <> rest) `shouldSatisfy` isLeft
      parseCueSheet "" ("REM COMMENT \"done\" extra" <> rest) `shouldSatisfy` isLeft
    it "at least one file should be declared" $ do
      bs <- B.readFile "cue-sheet-samples/parser-missing-file.cue"
      let es =
            foldMap
              etoks
              [ "CATALOG",
                "CDTEXTFILE",
                "FILE",
                "PERFORMER",
                "REM",
                "SONGWRITER",
                "TITLE"
              ]
      parseCueSheet "" bs
        `shouldFailWith` err 67 (ueof <> es)
    it "at least one track should be declared" $ do
      bs <- B.readFile "cue-sheet-samples/parser-missing-track.cue"
      parseCueSheet "" bs
        `shouldFailWith` err 109 (ueof <> etoks "REM" <> etoks "TRACK")
    it "at least one non-zero index should be declared" $ do
      bs <- B.readFile "cue-sheet-samples/parser-missing-index.cue"
      let e = wrappedTrivial (ueof <> elabel "INDEX 01" <> etoks "REM")
      parseCueSheet "" bs
        `shouldFailWith` errFancy 174 (cstm (Eec (Just 1) e))
    it "reports the sheet, location and track when a REM follows the last INDEX 00" $ do
      let bs =
            "FILE album.wav WAVE\n\
            \  TRACK 08 MODEx/2xxx\n\
            \    INDEX 00 05:08:44\n\
            \    REM COMMENT Data\n"
      case parseCueSheet "incomplete.cue" bs of
        Left errBundle -> do
          let message = errorBundlePretty errBundle
          message `shouldContain` "incomplete.cue:5:1:"
          message `shouldContain` "INDEX 01"
          message `shouldContain` "track 8"
        Right _ -> expectationFailure "Accepted a track without INDEX 01"
    it "requires a track even when a file contains a REM" $ do
      let bs = "FILE album.wav WAVE\n  REM COMMENT Data\n"
      parseCueSheet "" bs `shouldSatisfy` isLeft
    it "groups tracks by INDEX 01 and preserves the file of each INDEX 00" $ do
      bs <- B.readFile "cue-sheet-samples/split-pregap.cue"
      sheet <- singleTrackSheet "Disc one.wav" Wave CueTrackAudio
      title <- mkCueText "Second song"
      performer <- mkCueText "Example artist"
      endOfFirst <- fromMmSsFf 3 45 16
      insideSecond <- fromMmSsFf 1 2 3
      endOfSecond <- fromMmSsFf 2 0 0
      let first = NE.head (cueFiles sheet)
          track = NE.head (cueFileTracks first)
          fourth =
            track
              { cueTrackTitle = Just title,
                cueTrackPerformer = Just performer,
                cueTrackPregapIndex = Just (PregapInPreviousFile endOfFirst),
                cueTrackIndices = NE.fromList [CueTime 0, CueTime 15]
              }
          fifth =
            track
              { cueTrackPregapIndex = Just (PregapInTrackFile insideSecond),
                cueTrackIndices = NE.singleton (CueTime 4800)
              }
          sixth =
            track
              { cueTrackPregapIndex = Just (PregapInPreviousFile endOfSecond),
                cueTrackIndices = NE.singleton (CueTime 5)
              }
          files =
            NE.fromList
              [ first,
                CueFile "Disc two.mp3" MP3 (NE.fromList [fourth, fifth]),
                CueFile "third.wav" Wave (NE.singleton sixth),
                CueFile "fourth.wav" Wave (NE.singleton track)
              ]
      parseCueSheet "" bs `shouldParse` sheet{cueFirstTrackNumber = 3, cueFiles = files}
    it "requires INDEX 01 in the new file after a split pregap" $ do
      let bs =
            "FILE one.wav WAVE\n\
            \  TRACK 01 AUDIO\n\
            \    INDEX 01 00:00:00\n\
            \  TRACK 02 AUDIO\n\
            \    INDEX 00 03:45:16\n\
            \FILE two.wav WAVE\n"
      case parseCueSheet "split.cue" bs of
        Left errBundle -> do
          let message = errorBundlePretty errBundle
          message `shouldContain` "split.cue:7:1:"
          message `shouldContain` "INDEX 01"
          message `shouldContain` "track 2"
        Right _ -> expectationFailure "Accepted a split track without INDEX 01"
      parseCueSheet "" (bs <> "    INDEX 02 00:00:00\n")
        `shouldSatisfy` isLeft
    it "rejects a file change before a track has any index" $ do
      let bs =
            "FILE one.wav WAVE\n\
            \  TRACK 01 AUDIO\n\
            \    INDEX 01 00:00:00\n\
            \  TRACK 02 AUDIO\n\
            \FILE two.wav WAVE\n\
            \    INDEX 01 00:00:00\n"
      parseCueSheet "" bs `shouldSatisfy` isLeft
    it "parses a normal CUE file without issues" $ do
      bs <- B.readFile "cue-sheet-samples/parser-normal.cue"
      sheet <- normalCueSheet
      parseCueSheet "" bs `shouldParse` sheet
    it "parses non-standard FLAC file type as WAVE" $ do
      let bs = "FILE \"CDImage.flac\" FLAC\n  TRACK 01 AUDIO\n    INDEX 01 00:00:00\n"
      sheet <- singleTrackSheet "CDImage.flac" Wave CueTrackAudio
      parseCueSheet "" bs `shouldParse` sheet
    it "parses unknown track types as non-audio data tracks" $ do
      let bs = "FILE \"CDImage.flac\" FLAC\n  TRACK 01 MODEx/2xxx\n    INDEX 01 00:00:00\n"
      sheet <- singleTrackSheet "CDImage.flac" Wave CueTrackMode2_2352
      parseCueSheet "" bs `shouldParse` sheet
    it "rejects invalid catalog number" $ do
      bs <- B.readFile "cue-sheet-samples/parser-invalid-catalog.cue"
      parseCueSheet "" bs
        `shouldFailWith` errFancy
          8
          (cstm (Eec Nothing (CueParserInvalidCatalog "123")))
    it "rejects invalid CUE text" $ do
      bs <- B.readFile "cue-sheet-samples/parser-invalid-text.cue"
      parseCueSheet "" bs
        `shouldFailWith` errFancy
          10
          (cstm (Eec Nothing (CueParserInvalidCueText "")))
    it "detects and reports tracks that appear out of order" $ do
      bs <- B.readFile "cue-sheet-samples/parser-track-out-of-order.cue"
      parseCueSheet "" bs
        `shouldFailWith` errFancy
          182
          (cstm (Eec Nothing CueParserTrackOutOfOrder))
    it "rejects invalid ISRC values" $ do
      bs <- B.readFile "cue-sheet-samples/parser-invalid-isrc.cue"
      parseCueSheet "" bs
        `shouldFailWith` errFancy
          161
          (cstm (Eec (Just 3) (CueParserInvalidTrackIsrc "123")))
    it "rejects invalid number of seconds" $ do
      bs <- B.readFile "cue-sheet-samples/parser-invalid-seconds.cue"
      parseCueSheet "" bs
        `shouldFailWith` errFancy
          168
          (cstm (Eec (Just 1) (CueParserInvalidSeconds 61)))
    it "rejects invalid number of frames" $ do
      bs <- B.readFile "cue-sheet-samples/parser-invalid-frames.cue"
      parseCueSheet "" bs
        `shouldFailWith` errFancy
          171
          (cstm (Eec (Just 1) (CueParserInvalidFrames 77)))
    it "detects and reports indices that appear out of order" $ do
      bs <- B.readFile "cue-sheet-samples/parser-index-out-of-order.cue"
      parseCueSheet "" bs
        `shouldFailWith` errFancy
          162
          (cstm (Eec (Just 1) CueParserTrackIndexOutOfOrder))
    it "rejects duplicate CATALOG command" $ do
      bs <- B.readFile "cue-sheet-samples/parser-duplicate-catalog.cue"
      let es =
            utoks "CATA"
              <> foldMap
                etoks
                [ "CDTEXTFILE",
                  "FILE",
                  "PERFORMER",
                  "REM",
                  "SONGWRITER",
                  "TITLE"
                ]
      parseCueSheet "" bs `shouldFailWith` err 22 es
    it "rejects duplicate CDTEXTFILE command" $ do
      bs <- B.readFile "cue-sheet-samples/parser-duplicate-cdtextfile.cue"
      let es =
            utoks "CDTE"
              <> foldMap
                etoks
                [ "CATALOG",
                  "FILE",
                  "PERFORMER",
                  "REM",
                  "SONGWRITER",
                  "TITLE"
                ]
      parseCueSheet "" bs `shouldFailWith` err 23 es
    it "rejects duplicate PERFORMER command" $ do
      bs <- B.readFile "cue-sheet-samples/parser-duplicate-performer.cue"
      let es =
            utoks "PERF"
              <> foldMap
                etoks
                [ "CATALOG",
                  "CDTEXTFILE",
                  "FILE",
                  "REM",
                  "SONGWRITER",
                  "TITLE"
                ]
      parseCueSheet "" bs `shouldFailWith` err 30 es
    it "rejects duplicate TITLE command" $ do
      bs <- B.readFile "cue-sheet-samples/parser-duplicate-title.cue"
      let es =
            utoks "TITL"
              <> foldMap
                etoks
                [ "CATALOG",
                  "CDTEXTFILE",
                  "FILE",
                  "PERFORMER",
                  "REM",
                  "SONGWRITER"
                ]
      parseCueSheet "" bs `shouldFailWith` err 17 es
    it "rejects duplicate SONGWRITER command" $ do
      bs <- B.readFile "cue-sheet-samples/parser-duplicate-songwriter.cue"
      let es =
            utoks "SONG"
              <> foldMap
                etoks
                [ "CATALOG",
                  "CDTEXTFILE",
                  "FILE",
                  "PERFORMER",
                  "REM",
                  "TITLE"
                ]
      parseCueSheet "" bs `shouldFailWith` err 18 es
    it "rejects duplicate FLAGS command (in track)" $ do
      bs <- B.readFile "cue-sheet-samples/parser-duplicate-track-flags.cue"
      let es =
            wrappedTrivial $
              utoks "FLAGS"
                <> foldMap
                  etoks
                  [ "INDEX",
                    "ISRC",
                    "PERFORMER",
                    "PREGAP",
                    "REM",
                    "SONGWRITER",
                    "TITLE"
                  ]
      parseCueSheet "" bs
        `shouldFailWith` errFancy 144 (cstm (Eec (Just 1) es))
    it "rejects duplicate ISRC command (in track)" $ do
      bs <- B.readFile "cue-sheet-samples/parser-duplicate-track-isrc.cue"
      let es =
            wrappedTrivial $
              utoks "ISRC "
                <> foldMap
                  etoks
                  [ "FLAGS",
                    "INDEX",
                    "PERFORMER",
                    "PREGAP",
                    "REM",
                    "SONGWRITER",
                    "TITLE"
                  ]
      parseCueSheet "" bs
        `shouldFailWith` errFancy 152 (cstm (Eec (Just 1) es))
    it "rejects duplicate PERFORMER command (in track)" $ do
      bs <- B.readFile "cue-sheet-samples/parser-duplicate-track-performer.cue"
      let es =
            wrappedTrivial $
              utoks "PERFO"
                <> foldMap
                  etoks
                  [ "FLAGS",
                    "INDEX",
                    "ISRC",
                    "PREGAP",
                    "REM",
                    "SONGWRITER",
                    "TITLE"
                  ]
      parseCueSheet "" bs
        `shouldFailWith` errFancy 156 (cstm (Eec (Just 1) es))
    it "rejects duplicate TITLE command (in track)" $ do
      bs <- B.readFile "cue-sheet-samples/parser-duplicate-track-title.cue"
      let es =
            wrappedTrivial $
              utoks "TITLE"
                <> foldMap
                  etoks
                  [ "FLAGS",
                    "INDEX",
                    "ISRC",
                    "PERFORMER",
                    "PREGAP",
                    "REM",
                    "SONGWRITER"
                  ]
      parseCueSheet "" bs
        `shouldFailWith` errFancy 146 (cstm (Eec (Just 1) es))
    it "rejects duplicate SONGWRITER command (in track)" $ do
      bs <- B.readFile "cue-sheet-samples/parser-duplicate-track-songwriter.cue"
      let es =
            wrappedTrivial $
              utoks "SONGW"
                <> foldMap
                  etoks
                  [ "FLAGS",
                    "INDEX",
                    "ISRC",
                    "PERFORMER",
                    "PREGAP",
                    "REM",
                    "TITLE"
                  ]
      parseCueSheet "" bs
        `shouldFailWith` errFancy 150 (cstm (Eec (Just 1) es))
    it "rejects duplicate PREGAP command (in track)" $ do
      bs <- B.readFile "cue-sheet-samples/parser-duplicate-track-pregap.cue"
      let es =
            wrappedTrivial $
              utoks "PREGA"
                <> foldMap
                  etoks
                  [ "FLAGS",
                    "INDEX",
                    "ISRC",
                    "PERFORMER",
                    "REM",
                    "SONGWRITER",
                    "TITLE"
                  ]
      parseCueSheet "" bs
        `shouldFailWith` errFancy 176 (cstm (Eec (Just 1) es))
    it "rejects duplicate POSTGAP command (in track)" $ do
      bs <- B.readFile "cue-sheet-samples/parser-duplicate-track-postgap.cue"
      let es =
            foldMap
              etoks
              [ "FILE",
                "REM",
                "TRACK"
              ]
      parseCueSheet "" bs
        `shouldFailWith` err 199 (utok 80 <> es <> eeof)

testSheet :: MonadThrow m => m CueSheet
testSheet = do
  performer <- mkCueText "Faithless"
  title <- mkCueText "Live in Berlin"
  trackTitle <- mkCueText "Reverence"
  genreKey <- mkCueText "GENRE"
  genreValue <- mkCueText "Electronica"
  return
    CueSheet
      { cueCatalog = Nothing,
        cueCdTextFile = Nothing,
        cuePerformer = Just performer,
        cueTitle = Just title,
        cueSongwriter = Nothing,
        cueFirstTrackNumber = 1,
        cueRem = [(genreKey, genreValue)],
        cueFiles =
          NE.fromList
            [ CueFile
                { cueFileName = "Faithless - Live in Berlin.mp3",
                  cueFileType = MP3,
                  cueFileTracks =
                    NE.fromList
                      [ CueTrack
                          { cueTrackDigitalCopyPermitted = False,
                            cueTrackFourChannelAudio = False,
                            cueTrackPreemphasisEnabled = False,
                            cueTrackSerialCopyManagement = False,
                            cueTrackType = CueTrackAudio,
                            cueTrackIsrc = Nothing,
                            cueTrackTitle = Just trackTitle,
                            cueTrackPerformer = Just performer,
                            cueTrackSongwriter = Nothing,
                            cueTrackPregap = Nothing,
                            cueTrackPregapIndex = Nothing,
                            cueTrackIndices =
                              NE.fromList
                                [CueTime 3, CueTime 151],
                            cueTrackPostgap = Nothing
                          }
                      ]
                }
            ]
      }

normalCueSheet :: MonadThrow m => m CueSheet
normalCueSheet = do
  performer <- mkCueText "Faithless"
  catalog <- mkMcn "1112223334445"
  title <- mkCueText "Live in Berlin"
  track1Title <- mkCueText "Reverence"
  track2Title <- mkCueText "She's My Baby"
  track3Title <- mkCueText "Take the Long Way Home"
  track4Title <- mkCueText "Insomnia"
  track5Title <- mkCueText "Bring the Family Back"
  track6Title <- mkCueText "Salva Mea"
  track7Title <- mkCueText "Dirty Old Man"
  track8Title <- mkCueText "God Is a DJ"
  dateKey <- mkCueText "DATE"
  dateValue <- mkCueText "1998"
  genreKey <- mkCueText "GENRE"
  genreValue <- mkCueText "Electronica"
  return
    CueSheet
      { cueCatalog = Just catalog,
        cueCdTextFile = Just "blah-blah.txt",
        cuePerformer = Just performer,
        cueTitle = Just title,
        cueSongwriter = Nothing,
        cueFirstTrackNumber = 1,
        cueRem = [(genreKey, genreValue), (dateKey, dateValue)],
        cueFiles =
          NE.fromList
            [ CueFile
                { cueFileName = "Faithless - Live in Berlin.mp3",
                  cueFileType = MP3,
                  cueFileTracks =
                    NE.fromList
                      [ CueTrack
                          { cueTrackDigitalCopyPermitted = False,
                            cueTrackFourChannelAudio = False,
                            cueTrackPreemphasisEnabled = False,
                            cueTrackSerialCopyManagement = False,
                            cueTrackType = CueTrackAudio,
                            cueTrackIsrc = Nothing,
                            cueTrackTitle = Just track1Title,
                            cueTrackPerformer = Just performer,
                            cueTrackSongwriter = Nothing,
                            cueTrackPregap = Just (CueTime 75),
                            cueTrackPregapIndex = Nothing,
                            cueTrackIndices = NE.fromList [CueTime 0],
                            cueTrackPostgap = Nothing
                          },
                        CueTrack
                          { cueTrackDigitalCopyPermitted = False,
                            cueTrackFourChannelAudio = False,
                            cueTrackPreemphasisEnabled = False,
                            cueTrackSerialCopyManagement = False,
                            cueTrackType = CueTrackAudio,
                            cueTrackIsrc = Nothing,
                            cueTrackTitle = Just track2Title,
                            cueTrackPerformer = Just performer,
                            cueTrackSongwriter = Nothing,
                            cueTrackPregap = Nothing,
                            cueTrackPregapIndex = Nothing,
                            cueTrackIndices = NE.fromList [CueTime 30150],
                            cueTrackPostgap = Nothing
                          },
                        CueTrack
                          { cueTrackDigitalCopyPermitted = False,
                            cueTrackFourChannelAudio = False,
                            cueTrackPreemphasisEnabled = False,
                            cueTrackSerialCopyManagement = False,
                            cueTrackType = CueTrackAudio,
                            cueTrackIsrc = Nothing,
                            cueTrackTitle = Just track3Title,
                            cueTrackPerformer = Just performer,
                            cueTrackSongwriter = Nothing,
                            cueTrackPregap = Nothing,
                            cueTrackPregapIndex = Nothing,
                            cueTrackIndices = NE.fromList [CueTime 49050],
                            cueTrackPostgap = Just (CueTime 76)
                          },
                        CueTrack
                          { cueTrackDigitalCopyPermitted = False,
                            cueTrackFourChannelAudio = False,
                            cueTrackPreemphasisEnabled = False,
                            cueTrackSerialCopyManagement = False,
                            cueTrackType = CueTrackAudio,
                            cueTrackIsrc = Nothing,
                            cueTrackTitle = Just track4Title,
                            cueTrackPerformer = Just performer,
                            cueTrackSongwriter = Nothing,
                            cueTrackPregap = Nothing,
                            cueTrackPregapIndex = Nothing,
                            cueTrackIndices =
                              NE.fromList
                                [CueTime 76800, CueTime 76805],
                            cueTrackPostgap = Nothing
                          },
                        CueTrack
                          { cueTrackDigitalCopyPermitted = False,
                            cueTrackFourChannelAudio = False,
                            cueTrackPreemphasisEnabled = True,
                            cueTrackSerialCopyManagement = False,
                            cueTrackType = CueTrackAudio,
                            cueTrackIsrc = Nothing,
                            cueTrackTitle = Just track5Title,
                            cueTrackPerformer = Just performer,
                            cueTrackSongwriter = Nothing,
                            cueTrackPregap = Nothing,
                            cueTrackPregapIndex = Nothing,
                            cueTrackIndices = NE.fromList [CueTime 115800],
                            cueTrackPostgap = Nothing
                          },
                        CueTrack
                          { cueTrackDigitalCopyPermitted = False,
                            cueTrackFourChannelAudio = False,
                            cueTrackPreemphasisEnabled = False,
                            cueTrackSerialCopyManagement = False,
                            cueTrackType = CueTrackAudio,
                            cueTrackIsrc = Nothing,
                            cueTrackTitle = Just track6Title,
                            cueTrackPerformer = Just performer,
                            cueTrackSongwriter = Nothing,
                            cueTrackPregap = Nothing,
                            cueTrackPregapIndex = Nothing,
                            cueTrackIndices = NE.fromList [CueTime 138750],
                            cueTrackPostgap = Nothing
                          },
                        CueTrack
                          { cueTrackDigitalCopyPermitted = False,
                            cueTrackFourChannelAudio = False,
                            cueTrackPreemphasisEnabled = False,
                            cueTrackSerialCopyManagement = False,
                            cueTrackType = CueTrackAudio,
                            cueTrackIsrc = Nothing,
                            cueTrackTitle = Just track7Title,
                            cueTrackPerformer = Just performer,
                            cueTrackSongwriter = Nothing,
                            cueTrackPregap = Nothing,
                            cueTrackPregapIndex = Nothing,
                            cueTrackIndices = NE.fromList [CueTime 172800],
                            cueTrackPostgap = Nothing
                          },
                        CueTrack
                          { cueTrackDigitalCopyPermitted = False,
                            cueTrackFourChannelAudio = False,
                            cueTrackPreemphasisEnabled = False,
                            cueTrackSerialCopyManagement = False,
                            cueTrackType = CueTrackAudio,
                            cueTrackIsrc = Nothing,
                            cueTrackTitle = Just track8Title,
                            cueTrackPerformer = Just performer,
                            cueTrackSongwriter = Nothing,
                            cueTrackPregap = Nothing,
                            cueTrackPregapIndex = Nothing,
                            cueTrackIndices = NE.fromList [CueTime 191625],
                            cueTrackPostgap = Nothing
                          }
                      ]
                }
            ]
      }

singleTrackSheet :: (MonadThrow m) => FilePath -> CueFileType -> CueTrackType -> m CueSheet
singleTrackSheet fileName fileType trackType =
  return
    CueSheet
      { cueCatalog = Nothing,
        cueCdTextFile = Nothing,
        cuePerformer = Nothing,
        cueTitle = Nothing,
        cueSongwriter = Nothing,
        cueFirstTrackNumber = 1,
        cueRem = [],
        cueFiles =
          NE.fromList
            [ CueFile
                { cueFileName = fileName,
                  cueFileType = fileType,
                  cueFileTracks =
                    NE.fromList
                      [ CueTrack
                          { cueTrackDigitalCopyPermitted = False,
                            cueTrackFourChannelAudio = False,
                            cueTrackPreemphasisEnabled = False,
                            cueTrackSerialCopyManagement = False,
                            cueTrackType = trackType,
                            cueTrackIsrc = Nothing,
                            cueTrackTitle = Nothing,
                            cueTrackPerformer = Nothing,
                            cueTrackSongwriter = Nothing,
                            cueTrackPregap = Nothing,
                            cueTrackPregapIndex = Nothing,
                            cueTrackIndices = NE.fromList [CueTime 0],
                            cueTrackPostgap = Nothing
                          }
                      ]
                }
            ]
      }

-- | Construct 'CueParserFailure' from given @'ET' 'Word8'@ thing.
wrappedTrivial :: ET ByteString -> CueParserFailure
wrappedTrivial xs =
  case err 0 xs of
    TrivialError _ us es -> CueParserTrivialError us es
    _ -> error "Ooops!"

-- | Quickly make a custom error component.
cstm :: e -> EF e
cstm = fancy . ErrorCustom
{-# INLINE cstm #-}
