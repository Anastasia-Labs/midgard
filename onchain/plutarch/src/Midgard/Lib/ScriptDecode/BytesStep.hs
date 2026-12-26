{- | The byte-string class of @lib/midgard/script-decode-v1.ak@
(@is_bytes_control_v1@, @step_bytes_v1@): a Flat byte string's filler and its
chunks, committed to a blob sink or, for a Value key, kept whole. Every other
control stops the segment.
-}
module Midgard.Lib.ScriptDecode.BytesStep (
  pisBytesControl,
  pbytesStep,
  pbytesTick,
  putf8Push,
) where

import Midgard.Lib.Data (pats, pcaseInt, pconstr, pconstrOf, pguard, pinvert, pnonEmpty, (#&&), (#/=), (#||))
import Midgard.Lib.ScriptDecode.Exec
import Midgard.Lib.ScriptDecode.Machine (controlBytes, controlData, controlFiller, controlNat, controlValueReturn)
import Midgard.Lib.ScriptDecode.Sink (pemptySink, psinkLength, psinkPush, psinkRoot)
import Midgard.Lib.ScriptDecode.Summary (pbytesMemory, pbytesSummary)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusCore.Data qualified as PD

-- | @is_bytes_control_v1@ on a control's index.
pisBytesControl :: Term s PInteger -> Term s PBool
pisBytesControl idx = idx #== pconstant controlFiller #|| idx #== pconstant controlBytes

-- | @step_bytes_v1@.
pbytesStep :: Env s -> Term s PData -> Term s (PBuiltinList PData) -> Term s PByteString -> Term s PInteger -> Term s PData
pbytesStep = psegment pbytesTick

-- | @BytesPurpose@ indices.
purposeString, purposeCurrency, purposeToken, purposeData :: Integer
purposeString = 1
purposeCurrency = 2
purposeToken = 3
purposeData = 4

maxValueKeyBytes :: Integer
maxValueKeyBytes = 32

-- | A refusal of the tick's own state.
refusal :: K p s -> Integer -> Term s PInteger -> Term s PData
refusal k cls = k.refuse (pconstant cls)

-- | @tick_bytes_class@.
pbytesTick :: Tick NoPart s
pbytesTick env k ex idx fields =
  pif
    (idx #== pconstant controlFiller)
    (pfiller env k ex fields)
    (pif (idx #== pconstant controlBytes) (pbytes env k ex fields) (k.finish ex))

-- | @tick_filler@: the filler up to the next byte boundary, then the chunks.
pfiller :: Env s -> K NoPart s -> Ex NoPart s -> Term s (PBuiltinList PData) -> Term s PData
pfiller env k ex fields =
  pnonEmpty fields $ \purpose _ ->
    plet (pnextSetBit # env.window # ex.cursor # env.flatLength) $ \q ->
      pif (q #< 0) (refusal k classFlatTruncated env.flatBits) $
        plet (q + 1) $ \after ->
          pif (pmod # after # 8 #/= 0) (refusal k classFlatBadPadding after) $
            plet (pconstr purpose $ \tag _ -> tag) $ \purposeIdx ->
              pif
                (purposeIdx #== pconstant purposeData)
                ( k.next
                    (ppush ex (pconstant (PD.Constr frameDataRoot [])))
                      { cursor = after
                      , control = pconstrOf controlData [pconstrOf 0 [pI (pdiv # after # 8), pI 0], pconstant (PD.Constr 0 [])]
                      }
                )
                ( k.go
                    after
                    ( pconstrOf
                        controlBytes
                        [ purpose
                        , pif
                            (purposeIdx #== pconstant purposeCurrency #|| purposeIdx #== pconstant purposeToken)
                            (pconstant (PD.Constr 1 [PD.B "", PD.I 0]))
                            (pconstrOf 0 [pemptySink, pI 0])
                        ]
                    )
                )

-- | @tick_bytes@: one chunk, or the end of the byte string.
pbytes :: Env s -> K NoPart s -> Ex NoPart s -> Term s (PBuiltinList PData) -> Term s PData
pbytes env k ex fields =
  pats [0, 1] fields $ \case
    [purpose, acc] ->
      plet ex.cursor $ \cursor ->
        plet (pdiv # cursor # 8) $ \position ->
          pif (env.flatLength #<= position) (refusal k classFlatTruncated cursor) $
            plet (pindexByte # env.window # position) $ \n ->
              plet (pconstr purpose $ \tag _ -> tag) $ \purposeIdx ->
                pif (n #== 0) (pbytesDone k ex (cursor + 8) purposeIdx acc) $
                  pif (env.flatLength #< position + 1 + n) (refusal k classFlatTruncated cursor) $
                    plet (psliceBS # (position + 1) # n # env.window) $ \chunk ->
                      pconstr acc $ \accIdx accFields ->
                        pats [0, 1] accFields $ \case
                          [first, second] ->
                            k.go
                              (cursor + 8 * (1 + n))
                              ( pconstrOf
                                      controlBytes
                                      [ purpose
                                      , pcaseInt
                                          accIdx
                                          [ plet (pasInt # second) $ \utf8 ->
                                              pconstrOf
                                                0
                                                [ psinkPush # first # chunk
                                                , pif (purposeIdx #== pconstant purposeString #&& 0 #<= utf8) (pI (putf8Push # utf8 # chunk)) second
                                                ]
                                          , plet (pasInt # second + n) $ \len ->
                                              pconstrOf
                                                1
                                                [ pif (len #<= pconstant maxValueKeyBytes) (pB (pasByteStr # first <> chunk)) first
                                                , pI len
                                                ]
                                          ]
                                      ]
                              )
                          _ -> perror
    _ -> perror

-- | @bytes_done@: the byte string ends at bit @after@.
pbytesDone :: K NoPart s -> Ex NoPart s -> Term s PInteger -> Term s PInteger -> Term s PData -> Term s PData
pbytesDone k ex after purposeIdx acc =
  pconstr acc $ \accIdx accFields ->
    pats [0, 1] accFields $ \case
      [first, second] ->
        pcaseInt
          accIdx
          [ plet (purposeIdx #== pconstant purposeString) $ \isString ->
              -- Aiken binds `length` before the refusal and names it three
              -- times, so it is not moved into the branch: the sink is read first.
              plet (psinkLength # first) $ \len ->
                pif (isString #&& pasInt # second #/= 0) (refusal k classInvalidUtf8 after) $
                  k.go
                    after
                    ( pconstrOf
                        controlValueReturn
                        [pbytesSummary # len # (psinkRoot # first), pI (pif isString (pdiv # len # 4) (pbytesMemory # len))]
                    )
          , pif (pconstant maxValueKeyBytes #< pasInt # second) (refusal k classNonCanonicalValue after) $
              plet (pasByteStr # first) $ \key ->
                ppop ex (k.finish ex) $ \frame popped ->
                  pconstr frame $ \frameIdx frameFields ->
                    let some = pconstrOf 0 [first]
                        invalid' previous invalid = pbool (pboolOf invalid #|| pinvert (pkeyFollows previous key))
                     in pif
                          (purposeIdx #== pconstant purposeCurrency)
                          ( pguard (frameIdx #== pconstant frameAssetOuter) $
                              pats [0, 1, 2, 3] frameFields $ \case
                                [count, previous, invalid, total] ->
                                  k.next
                                    ( ppush
                                        (ppush popped (pconstrOf frameAssetOuter [count, some, invalid' previous invalid, total]))
                                        (pconstrOf frameAssetInner [first, pI 0, pconstant (PD.Constr 1 []), pfalse])
                                    )
                                      { cursor = after
                                      , control = pconstant (PD.Constr 12 [])
                                      }
                                _ -> perror
                          )
                          ( pguard (frameIdx #== pconstant frameAssetInner) $
                              pats [0, 1, 2, 3] frameFields $ \case
                                [currency, count, previous, invalid] ->
                                  k.next
                                    (ppush popped (pconstrOf frameAssetInner [currency, count, some, invalid' previous invalid]))
                                      { cursor = after
                                      , control = pconstrOf controlNat [pconstrOf 2 [first], pI after, pI 0, pI 0, pI 1, pfalse]
                                      }
                                _ -> perror
                          )
          ]
      _ -> perror

-- | @key_follows(previous, key)@: @None@, or @Some(prior)@ with @prior < key@.
pkeyFollows :: Term s PData -> Term s PByteString -> Term s PBool
pkeyFollows previous key =
  pconstr previous $ \tag fields ->
    pif (tag #== 1) (pconstant True) (pasByteStr # pnonEmpty fields const #< key)

-- UTF-8 -----------------------------------------------------------------------

{- | @utf8_push(state, bytes)@: a chunk of ASCII between characters is taken
whole; otherwise byte by byte, until a byte is invalid.
-}
putf8Push :: Term s (PInteger :--> PByteString :--> PInteger)
putf8Push = phoistAcyclic $ plam $ \state chunk ->
  plet (plengthBS # chunk) $ \len ->
    pif
      (state #== 0 #&& pcountSetBits # (pandBytes # pconstant False # chunk # (preplicateByte # len # 128)) #== 0)
      0
      ( ( pfix $ \self -> plam $ \st i ->
            pif (st #< 0 #|| len #<= i) st (self # (putf8Byte # st # (pindexByte # chunk # i)) # (i + 1))
        )
          # state
          # 0
      )
  where
    pandBytes :: Term s (PBool :--> PByteString :--> PByteString :--> PByteString)
    pandBytes = punsafeBuiltin PLC.AndByteString
    preplicateByte :: Term s (PInteger :--> PInteger :--> PByteString)
    preplicateByte = punsafeBuiltin PLC.ReplicateByte

-- | @utf8_byte(state, byte)@.
putf8Byte :: Term s (PInteger :--> PInteger :--> PInteger)
putf8Byte = phoistAcyclic $ plam $ \state b ->
  pif
    (state #== 0)
    ( pif (b #< 128) 0 $
        pif (b #< 194) (-1) $
          pif (b #< 224) (need 1 128 191) $
            pif (b #== 224) (need 2 160 191) $
              pif (b #== 237) (need 2 128 159) $
                pif (b #< 240) (need 2 128 191) $
                  pif (b #== 240) (need 3 144 191) $
                    pif (b #< 244) (need 3 128 191) $
                      pif (b #== 244) (need 3 128 143) (-1)
    )
    ( pif (b #< pmod # (pdiv # state # 256) # 256 #|| pmod # state # 256 #< b) (-1) $
        plet (pdiv # state # 65536) $ \remaining ->
          pif (remaining #== 1) 0 ((remaining - 1) * 65536 + 128 * 256 + 191)
    )
  where
    need :: Integer -> Integer -> Integer -> Term s PInteger
    need n low high = pconstant (n * 65536 + low * 256 + high)
