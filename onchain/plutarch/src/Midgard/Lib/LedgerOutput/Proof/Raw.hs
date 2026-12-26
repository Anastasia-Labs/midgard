{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Canonical 17-item ledger-output-proof (LOP) control frame grammar and
reference-script-auth role table (K127-lo-proof, Part 1 of 2):

* @onchain/aiken/lib/midgard/ledger-output-proof-raw.ak@ (100%):
  'PFrame', 'itemCount', 'spanWindowIndex', 'firstFactIndex', 'pencodeItem',
  'popen', 'pspanWindow', 'pspanWindowData', 'pfact', 'pfactData', 'pitem',
  'pinteger', 'pbytes', 'pencode', 'preplace'.
* @onchain/aiken/lib/midgard/ledger-output-proof-roles.ak@ (100%):
  'pstageRole', 'pdescriptorRole', 'spanAttestationRole',
  'scalarIntegerAttestationRole', 'scalarBytesAttestationRole',
  'pstageAttestationRoles'.

A 'PFrame' is the raw 17-element @PBuiltinList PData@ of the decoded CBOR
array, giving O(1) conversion from/to @Data@. 'pencodeItem' counts list length
and encodes elements in a single walk and uses 'pserialiseData' directly for
both integer and byte-string atoms. 'popen' decodes the canonical 17-item
'pencodeItem' grammar directly in a single forward pass without linking
@cbor_deserialise@ or round-tripping 'pencodeItem'.
-}
module Midgard.Lib.LedgerOutput.Proof.Raw (
  -- * Constants
  itemCount,
  spanWindowIndex,
  firstFactIndex,

  -- * Frame type and accessors
  PFrame (..),
  pfromFrameData,
  ptoFrameData,
  pencodeItem,
  pencode,
  popen,
  popenDeserialise,
  pspanWindow,
  pspanWindowData,
  pfact,
  pfactData,
  pitem,
  pinteger,
  pbytes,
  preplace,

  -- * Role table (@midgard/ledger_output_proof_roles@)
  spanAttestationRole,
  scalarIntegerAttestationRole,
  scalarBytesAttestationRole,
  pstageRole,
  pdescriptorRole,
  pstageAttestationRoles,
) where

import Data.ByteString (ByteString)
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Cbor.Deserialise (dataBound, pdecode)
import Midgard.Lib.Data (
  pcaseInt,
  pcaseList,
  pconsByte,
  pconstr,
  pconstrOf,
  pfieldsN,
  pguard,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt, pcborHead)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusCore.Data qualified as PD

-- Constants --------------------------------------------------------------------

itemCount, spanWindowIndex, firstFactIndex :: Integer
itemCount = 17
spanWindowIndex = 12
firstFactIndex = 13

-- Frame representation ---------------------------------------------------------

-- | Opaque 17-item LOP control frame (@raw.Frame@).
newtype PFrame (s :: S) = PFrame (Term s (PBuiltinList PData))
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)
  deriving (PlutusType) via (DeriveNewtypePlutusType PFrame)

-- | Zero-copy conversion from a @ListData@ of 17 frame items.
pfromFrameData :: Term s PData -> Term s PFrame
pfromFrameData d = pcon (PFrame (pasList # d))

-- | Zero-copy conversion to a @ListData@ of 17 frame items.
ptoFrameData :: Term s PFrame -> Term s PData
ptoFrameData f = plistData # pto f

pchooseDataB :: Term s (PData :--> a :--> a :--> a :--> a :--> a :--> a)
pchooseDataB = pforce (punsafeBuiltin PLC.ChooseData)

-- | Encode a list of items with @enc@, handing @(count, concatenatedBytes)@ to @k@ in one walk.
pencodeListWithLen ::
  Term s ((PData :--> PByteString) :--> PBuiltinList PData :--> (PInteger :--> PByteString :--> r) :--> r)
pencodeListWithLen = phoistAcyclic $ plam $ \enc xs k ->
  let go = pfix $ \self -> plam $ \ys n cont ->
        pcaseList ys (cont # n # pconstant "") $ \h t ->
          plet (enc # h) $ \eh ->
            self # t # (n + 1) # plam (\total rest -> cont # total # (eh <> rest))
   in go # xs # 0 # k

-- | @ledger_output_proof_raw.encode_item(item)@.
pencodeItem :: Term s (PData :--> PByteString)
pencodeItem = phoistAcyclic $ pfix $ \self -> plam $ \item ->
  plet (pdelay (pserialiseData # item)) $ \serAtom ->
    pforce $
      pchooseDataB
        # item
        # pdelay
          ( pconstr item $ \tag fs ->
              pcaseInt
                tag
                [ pnonEmpty fs $ \v more ->
                    pnoMore more (pconstant "\xd8\x79\x9f" <> self # v <> pconstant "\xff")
                , pnoMore fs (pconstant "\xd8\x7a\x80")
                ]
          )
        # pdelay perror
        # pdelay
          ( pencodeListWithLen # self # (pasList # item) # plam
              ( \len body ->
                  pcborHead # 128 # len <> body
              )
          )
        # serAtom
        # serAtom

-- | @ledger_output_proof_raw.encode(frame)@.
pencode :: Term s (PFrame :--> PByteString)
pencode = phoistAcyclic $ plam $ \frame ->
  pconstant "\x91" <> pencodeItems # pto frame
  where
    pencodeItems = pfix $ \self -> plam $ \xs ->
      pcaseList xs (pconstant "") $ \h t -> pencodeItem # h <> self # t

-- | @ledger_output_proof_raw.open(control_cbor)@.
-- Single-pass canonical decoder for the exact 17-item 'pencodeItem' grammar
-- (@d8 7a 80@, @d8 79 9f <item> ff@, definite arrays @80..9b@, canonical
-- @serialiseData@ integers and definite\/64B-chunked bytes), matching Aiken's
-- accept\/fail set on every byte string without linking @cbor_deserialise@ or
-- re-encoding the 12-item tail.
popen :: Term s (PByteString :--> PFrame)
popen = phoistAcyclic $ plam $ \controlCbor ->
  pguard (pbyteAt controlCbor 0 #== 0x91 #&& pbyteAt controlCbor 1 #== 0x01) $
    plet (pbyteAt controlCbor 2) $ \st ->
      pguard (st #<= 6) $
        plet
          ( plam $ \w lo o k ->
              plet (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # o # w # controlCbor)) $ \v ->
                pguard (lo #< v) (k # v # (o + w))
          )
          $ \readWide ->
            plet
              ( plam $ \addl o k ->
                  pcaseInt
                    addl
                    [ plet (pbyteAt controlCbor o) $ \v ->
                        pguard (23 #< v) (k # v # (o + 1))
                    , readWide # 2 # 255 # o # k
                    , readWide # 4 # 65_535 # o # k
                    , readWide # 8 # 4_294_967_295 # o # k
                    ]
              )
              $ \readUint ->
                plet
                  ( plam $ \b o k ->
                      pif
                        (b #< 0x58)
                        (plet (b - 0x40) $ \sz -> k # (psliceBS # o # sz # controlCbor) # (o + sz))
                        ( pif
                            (b #== 0x58)
                            ( plet (pbyteAt controlCbor o) $ \sz ->
                                pguard (24 #<= sz #&& sz #<= 64) $
                                  k # (psliceBS # (o + 1) # sz # controlCbor) # (o + 1 + sz)
                            )
                            ( pguard (b #== 0x5f) $
                                ( pfix $ \goChunk -> plam $ \co acc started ->
                                    plet (pbyteAt controlCbor co) $ \hd ->
                                      pif
                                        (hd #== 0x58 #&& pbyteAt controlCbor (co + 1) #== 64)
                                        ( plet (psliceBS # (co + 2) # 64 # controlCbor) $ \ch ->
                                            plet (pif started (acc <> ch) ch) $ \acc' ->
                                              plet (co + 66) $ \nx ->
                                                pif (started #&& pbyteAt controlCbor nx #== 0xff) (k # acc' # (nx + 1)) (goChunk # nx # acc' # pconstant True)
                                        )
                                        ( pguard started $
                                            plet
                                              ( plam $ \payOff sz ->
                                                  pguard (pbyteAt controlCbor (payOff + sz) #== 0xff) $
                                                    k # (acc <> psliceBS # payOff # sz # controlCbor) # (payOff + sz + 1)
                                              )
                                              $ \finish ->
                                                pif
                                                  (hd #== 0x58)
                                                  ( plet (pbyteAt controlCbor (co + 1)) $ \sz ->
                                                      pguard (24 #<= sz #&& sz #< 64) (finish # (co + 2) # sz)
                                                  )
                                                  (pguard (0x41 #<= hd #&& hd #< 0x58) (finish # (co + 1) # (hd - 0x40)))
                                        )
                                )
                                  # o
                                  # pconstant ""
                                  # pconstant False
                            )
                        )
                  )
                  $ \readCanonBytes ->
                    plet
                      ( plam $ \item ->
                          pfix $ \go -> plam $ \rem' o cont ->
                            pif
                              (rem' #== 0)
                              (cont # pcon PNil # o)
                              (item # o # plam (\x o1 -> go # (rem' - 1) # o1 # plam (\xs o2 -> cont # (pconsBuiltin # x # xs) # o2)))
                      )
                      $ \readItems ->
                        plet
                          ( pfix $ \self -> plam $ \off k ->
                              plet (pbyteAt controlCbor off) $ \b ->
                                pif
                                  (b #< 0x40)
                                  ( plet (0x20 #<= b) $ \isNeg ->
                                      plet (pif isNeg (b - 0x20) b) $ \low ->
                                        plet (plam $ \v next -> k # pI (pif isNeg (-1 - v) v) # next) $ \doneInt ->
                                          pif
                                            (low #< 24)
                                            (doneInt # low # (off + 1))
                                            (readUint # (low - 24) # (off + 1) # doneInt)
                                  )
                                  ( pif
                                      (b #< 0x60)
                                      (readCanonBytes # b # (off + 1) # plam (\bs next -> k # pB bs # next))
                                      ( pif
                                          (0x80 #<= b #&& b #< 0x9c)
                                          ( pif
                                              (b #== 0x80)
                                              (k # pconstant (PD.List []) # (off + 1))
                                              ( plet (plam $ \xs next -> k # (plistData # xs) # next) $ \doneList ->
                                                  pif
                                                    (b #< 0x98)
                                                    (readItems # self # (b - 0x80) # (off + 1) # doneList)
                                                    (readUint # (b - 0x98) # (off + 1) # plam (\cnt start -> readItems # self # cnt # start # doneList))
                                              )
                                          )
                                          ( pif
                                              (b #== 0xd8)
                                              ( plet (pbyteAt controlCbor (off + 1)) $ \t ->
                                                  pif
                                                    (t #== 0x7a)
                                                    (pguard (pbyteAt controlCbor (off + 2) #== 0x80) (k # pconstant (PD.Constr 1 []) # (off + 3)))
                                                    ( pguard (t #== 0x79 #&& pbyteAt controlCbor (off + 2) #== 0x9f) $
                                                        self # (off + 3) # plam (\v endV -> pguard (pbyteAt controlCbor endV #== 0xff) (k # pconstrOf 0 [v] # (endV + 1)))
                                                    )
                                              )
                                              ( pguard (b #== 0xc2 #|| b #== 0xc3) $
                                                  readCanonBytes # pbyteAt controlCbor (off + 1) # (off + 2) # plam
                                                    ( \mag next ->
                                                        pguard (9 #<= plengthBS # mag #&& pbyteAt mag 0 #/= 0) $
                                                          plet (pbyteStringToInteger # pmostSignificantFirst # mag) $ \v ->
                                                            k # pI (pif (b #== 0xc2) v (-1 - v)) # next
                                                    )
                                              )
                                          )
                                      )
                                  )
                          )
                          $ \readItem ->
                            readItem # 3 # plam
                              ( \idxD o4 ->
                                  pguard (0 #<= pasInt # idxD) $
                                    readItem # o4 # plam
                                      ( \lenD o5 ->
                                          pguard (0 #< pasInt # lenD) $
                                            pguard (pbyteAt controlCbor o5 #== 0x58 #&& pbyteAt controlCbor (o5 + 1) #== 0x20) $
                                              plet (psliceBS # (o5 + 2) # 32 # controlCbor) $ \comm ->
                                                readItems # readItem # 12 # (o5 + 34) # plam
                                                  ( \after5 endOff ->
                                                      pguard (endOff #== plengthBS # controlCbor) $
                                                        pcon
                                                          ( PFrame
                                                              ( pconsBuiltin
                                                                  # pconstant (PD.I 1)
                                                                  # ( pconsBuiltin
                                                                        # pI st
                                                                        # ( pconsBuiltin
                                                                              # idxD
                                                                              # (pconsBuiltin # lenD # (pconsBuiltin # pB comm # after5))
                                                                          )
                                                                    )
                                                              )
                                                          )
                                                  )
                                      )
                              )

-- | @ledger_output_proof_raw.open(control_cbor)@ backed by
-- "Midgard.Lib.Cbor.Deserialise" for callers that already link 'pdecode'
-- elsewhere (sharing the deserialiser instead of duplicating CBOR decoding).
popenDeserialise :: Term s (PByteString :--> PFrame)
popenDeserialise = phoistAcyclic $ plam $ \controlCbor ->
  plet (pasList # (pdecode # pconstant dataBound # controlCbor)) $ \items ->
    pfieldsN 5 items $ \case
      [vD, stD, idxD, lenD, commD] -> \after5 ->
        plet (pasInt # stD) $ \st ->
          plet (pasByteStr # commD) $ \comm ->
            pguard
              ( pasInt # vD #== 1
                  #&& 0 #<= st
                  #&& st #<= 6
                  #&& 0 #<= pasInt # idxD
                  #&& 0 #< pasInt # lenD
                  #&& plengthBS # comm #== 32
              )
              $ pencodeListWithLen # pencodeItem # after5 # plam
                ( \tailLen tailBytes ->
                    pguard
                      ( tailLen #== 12
                          #&& ( pconstant "\x91\x01"
                                  <> pconsByte
                                    # st
                                    # ( pserialiseData # idxD
                                          <> pserialiseData # lenD
                                          <> pconstant "\x58\x20"
                                          <> comm
                                          <> tailBytes
                                      )
                              )
                            #== controlCbor
                      )
                      (pcon (PFrame items))
                )
      _ -> \_ -> perror

-- | @ledger_output_proof_raw.item(frame, index)@. Fails if out of bounds.
pitem :: Term s (PFrame :--> PInteger :--> PData)
pitem = phoistAcyclic $ plam $ \frame idx ->
  pguard (0 #<= idx) (go # idx # pto frame)
  where
    go = pfix $ \self -> plam $ \i xs ->
      pnonEmpty xs $ \h t ->
        pif (i #== 0) h (self # (i - 1) # t)

-- | @ledger_output_proof_raw.integer(frame, index)@.
pinteger :: Term s (PFrame :--> PInteger :--> PInteger)
pinteger = phoistAcyclic $ plam $ \frame idx -> pasInt # (pitem # frame # idx)

-- | @ledger_output_proof_raw.bytes(frame, index)@.
pbytes :: Term s (PFrame :--> PInteger :--> PByteString)
pbytes = phoistAcyclic $ plam $ \frame idx -> pasByteStr # (pitem # frame # idx)

{- | @ledger_output_proof_raw.span_window(frame)@, returned as @Data@ of
@Option<(Int, Int, ByteArray)>@ (@Constr 1 []@ or @Constr 0 [Constr 0 [I start, I length, B digest]]@),
or unpacked via continuation in callers.
-}
pspanWindow ::
  Term s PFrame ->
  Term s r ->
  (Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s r) ->
  Term s r
pspanWindow frame onNone onSome =
  pconstr (pitem # frame # pconstant spanWindowIndex) $ \tag fs ->
    pcaseInt
      tag
      [ pnonEmpty fs $ \recD more ->
          pnoMore more $
            pfieldsN 3 (pasList # recD) $ \case
              [sD, lD, dD] -> \rMore ->
                pnoMore rMore $ onSome (pasInt # sD) (pasInt # lD) (pasByteStr # dD)
              _ -> \_ -> perror
      , pnoMore fs onNone
      ]

-- | @ledger_output_proof_raw.span_window_data(start, length, digest)@.
pspanWindowData :: Term s (PInteger :--> PInteger :--> PByteString :--> PData)
pspanWindowData = phoistAcyclic $ plam $ \start len digest ->
  pconstrOf
    0
    [ plistData
        # (pconsBuiltin # pI start # (pconsBuiltin # pI len # (pconsBuiltin # pB digest # pcon PNil)))
    ]

-- | @ledger_output_proof_raw.fact(frame, role)@.
pfact :: Term s (PFrame :--> PInteger :--> PMaybe PByteString)
pfact = phoistAcyclic $ plam $ \frame role ->
  pguard (0 #<= role) $
    pconstr (pitem # frame # (pconstant firstFactIndex + role)) $ \tag fs ->
      pcaseInt
        tag
        [ pnonEmpty fs $ \v more ->
            pnoMore more (pcon (PJust (pasByteStr # v)))
        , pnoMore fs (pcon PNothing)
        ]

-- | @ledger_output_proof_raw.fact_data(commitment)@.
pfactData :: Term s (PByteString :--> PData)
pfactData = phoistAcyclic $ plam $ \comm -> pconstrOf 0 [pB comm]

-- | @ledger_output_proof_raw.replace(frame, index, value)@.
preplace :: Term s (PFrame :--> PInteger :--> PData :--> PFrame)
preplace = phoistAcyclic $ plam $ \frame idx val ->
  pcon (PFrame (go # 0 # pto frame # idx # val))
  where
    go = pfix $ \self -> plam $ \i xs target v ->
      pcaseList xs (pcon PNil) $ \h t ->
        pif
          (i #== target)
          (pconsBuiltin # v # t)
          (pconsBuiltin # h # (self # (i + 1) # t # target # v))

-- Role table (@midgard/ledger_output_proof_roles@) -----------------------------

spanAttestationRole, scalarIntegerAttestationRole, scalarBytesAttestationRole :: ByteString
spanAttestationRole = "V1VtLopSpanYield"
scalarIntegerAttestationRole = "V1VtLopScalarIntegerYield"
scalarBytesAttestationRole = "V1VtLopScalarBytesYield"

-- | @ledger_output_proof_roles.stage_role(index)@ (0..23; out-of-range fails).
pstageRole :: Term s (PInteger :--> PByteString)
pstageRole = phoistAcyclic $ plam $ \idx ->
  pcaseInt
    idx
    [ pconstant "V1VtLopStructureYield"
    , pconstant "V1VtLopValueYield"
    , pconstant "V1VtLopDatumFoldMapYield"
    , pconstant "V1VtLopDatumFinalizeFrameYield"
    , pconstant "V1VtLopDatumHeadScalarYield"
    , pconstant "V1VtLopDatumAttachIntegerYield"
    , pconstant "V1VtLopDatumFoldListYield"
    , pconstant "V1VtLopDatumAdvanceIntegerYield"
    , pconstant "V1VtLopRefScriptYield"
    , pconstant "V1VtLopScriptHashYield"
    , pconstant "V1VtLopNativeScriptYield"
    , pconstant "V1VtLopStructureAssetsYield"
    , pconstant "V1VtLopStructureOptionalYield"
    , pconstant "V1VtLopStructureFinishYield"
    , pconstant "V1VtLopDatumHeadSequenceYield"
    , pconstant "V1VtLopDatumHeadMapYield"
    , pconstant "V1VtLopDatumHeadLargeCtorYield"
    , pconstant "V1VtLopDatumAttachBytesYield"
    , pconstant "V1VtLopDatumAdvanceBytesYield"
    , pconstant "V1VtLopDatumFinishYield"
    , pconstant "V1VtLopDatumLargeCtorYield"
    , pconstant "V1VtLopDatumLargeFieldsYield"
    , pconstant "V1VtLopDatumCloseYield"
    , pconstant spanAttestationRole
    ]

-- | @ledger_output_proof_roles.descriptor_role(index)@ (0..3; out-of-range fails).
pdescriptorRole :: Term s (PInteger :--> PByteString)
pdescriptorRole = phoistAcyclic $ plam $ \idx ->
  pcaseInt
    idx
    [ pconstant "V1VtLopDescScanFactsYield"
    , pconstant "V1VtLopDescRefScriptYield"
    , pconstant "V1VtLopDescDatumSummaryYield"
    , pconstant "V1VtLopDescValueSummaryYield"
    ]

-- | @ledger_output_proof_roles.stage_attestation_roles(index)@.
pstageAttestationRoles :: Term s (PInteger :--> PBuiltinList PByteString)
pstageAttestationRoles = phoistAcyclic $ plam $ \idx ->
  pif
    (idx #== 5 #|| idx #== 7)
    (pconsBuiltin # pconstant scalarIntegerAttestationRole # pcon PNil)
    ( pif
        (idx #== 17 #|| idx #== 18)
        (pconsBuiltin # pconstant scalarBytesAttestationRole # pcon PNil)
        (pcon PNil)
    )
