module Validators.AvailabilityChallengeYields.Timeout (tests) where

import Data.ByteString (ByteString)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.AvailabilityChallengeYields.Close hiding (tests)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "availability_challenge_yields.timeout"
    [ differentialPort ledger "availability_challenge_yields.timeout.withdraw" timeoutCases
    , differentialPort ledger "availability_challenge_yields.timeout.else" purposeCases
    ]

poolH, registeredH, activeH, retiredH, yieldH, descendantHash :: ByteString
poolH = bs 28 0x35
registeredH = bs 28 0x41
activeH = bs 28 0x42
retiredH = bs 28 0x43
yieldH = bs 28 0xb3
descendantHash = bs 28 0x5e

poolCs :: CurrencySymbol
poolCs = cs poolH

poolAddr :: Address
poolAddr = scriptAddr poolH

yieldCred :: Credential
yieldCred = ScriptCredential (ScriptHash (toBuiltin yieldH))

timeoutParams :: [Data]
timeoutParams = [B availabilityH, B hubH, B poolH, parameters]

-- ParametersV1 of the fixtures: bond, penalty, floor.
daBond, penalty, poolFloor :: Integer
daBond = 100_000_000
penalty = 25_000_000
poolFloor = 5_000_000

remaining, challengerFee :: Integer
remaining = 9_000_000
challengerFee = 300_000

bonded :: Data
bonded = Constr 0 []

withdrawing :: Data
withdrawing = Constr 1 [I 5]

poolOut :: Data -> Integer -> TxOut
poolOut d lovelace = TxOut poolAddr (value lovelace [(poolCs, tok "MIDGARD_DA_BOND_POOL", 1)]) (inline d) Nothing

-- | @(taken, fee_part, payout)@, computed apart from the validator.
split :: Integer -> (Integer, Integer, Integer)
split lovelace =
  let taken = min daBond (max 0 (lovelace - poolFloor))
      feePart = min penalty taken
   in (taken, feePart, taken - feePart)

timeoutR :: Integer -> Integer -> Integer -> Integer -> Integer -> Integer -> Integer -> Data
timeoutR hubIndex record terminal sqRedeemer poolIn poolOutIndex refund =
  Constr 3 [I 0, I hubIndex, I record, I terminal, I sqRedeemer, I poolIn, I poolOutIndex, I refund]

removeR :: ByteString -> ByteString -> Data
removeR hh name = Constr 4 [I 0, B hh, B name, Constr 0 [toData (ref 2), I 2]]

descendantName :: ByteString
descendantName = "MBLC" <> descendantHash

{- | An honest timeout: the record (input 0), the timed-out terminal (1), the
challenged node (2), the pool (3) and a descendant node the removal burns
(4); the challenger's output (0), the slashed pool (1) and the continued
node (2). Spend redeemers 0 to 4, the state queue's mint redeemer 5, the
availability policy's 6.
-}
timeoutWith :: Data -> Data -> Integer -> Integer -> Tx
timeoutWith c poolDatum poolLovelace fee' =
  let (taken, feePart, payout) = split poolLovelace
   in emptyTx
        { inputs =
            [ TxInInfo (ref 0) (recordOut c)
            , TxInInfo (ref 1) (terminalOut (terminalDatum (count c) true remaining false))
            , TxInInfo (ref 2) (nodeOut (nodeDatum c (challenged c) (some (B descendantHash))))
            , TxInInfo (ref 3) (poolOut poolDatum poolLovelace)
            , TxInInfo (ref 4) (TxOut (scriptAddr sqH) (value 3_000_000 [(sqCs, tok descendantName, 1)]) (inline (Constr 0 [I 0])) Nothing)
            ]
        , referenceInputs = [hubRefIn hubDatum]
        , outputs =
            [ refundOut (remaining - (fee' - feePart) + recordLovelace + payout)
            , poolOut poolDatum (poolLovelace - taken)
            , nodeOut (nodeDatum c (challenged c) none)
            ]
        , fee = fee'
        , mint = [(sqCs, tok descendantName, -1), (availCs, tok challengeName, -1), (availCs, tok terminalName, -1)]
        , withdrawals = [(yieldCred, 0)]
        , validRange = closedRange deadline (deadline + 1_000)
        , redeemers =
            [ (Spending (ref 0), coordinate 6)
            , (Spending (ref 1), coordinate 6)
            , (Spending (ref 2), Constr 0 [])
            , (Spending (ref 3), Constr 1 [I 0, I 5, I 9, I 1])
            , (Spending (ref 4), Constr 0 [])
            , (Minting sqCs, removeR headerHash challengeName)
            , (Minting availCs, honestR)
            , (Rewarding yieldCred, yieldR)
            ]
        }
  where
    count (Constr _ [_, _, _, _, _, List ds]) = toInteger (length ds)
    count _ = 0

honestR :: Data
honestR = timeoutR 0 0 1 5 3 1 0

fullPool :: Integer
fullPool = poolFloor + daBond + 1_000_000

timeoutTx :: Tx
timeoutTx = timeoutWith oneTranche bonded fullPool (penalty + challengerFee)

timeoutCase :: String -> Expect -> Tx -> Case
timeoutCase label verdict tx = Case {name = label, params = timeoutParams, scriptContext = rewardingContext tx yieldCred, expect = verdict}

withTimeoutR :: Data -> Tx -> Tx
withTimeoutR = withRedeemer (Minting availCs)

withRemoveR :: Data -> Tx -> Tx
withRemoveR = withRedeemer (Minting sqCs)

-- | The refund changed alone.
withRefund :: Integer -> Tx -> Tx
withRefund amount = onOutput 0 (const (refundOut amount))

honestRefund :: Integer
honestRefund = remaining - challengerFee + recordLovelace + (daBond - penalty)

honestTerminal :: Data
honestTerminal = terminalDatum 1 true remaining false

timeoutTerminal :: (Data -> Data) -> Tx
timeoutTerminal f = onInput (ref 1) (const (terminalOut (f honestTerminal))) timeoutTx

-- | Two tranches, a Withdrawing pool backing less than the penalty, the pool
-- output first and the refund second, the hub among other references, an
-- unbounded upper end.
timeoutTwo :: Tx
timeoutTwo =
  let tx = timeoutWith twoTranches withdrawing (poolFloor + 10_000_000) (10_000_000 + challengerFee)
   in withTimeoutR
        (timeoutR 1 0 1 5 3 0 1)
        tx
          { outputs = [tx.outputs !! 1, tx.outputs !! 0, tx.outputs !! 2]
          , referenceInputs = [walletIn (TxOutRef (txIdOf 0x20) 0), hubRefIn hubDatum, walletIn (TxOutRef (txIdOf 0xf0) 0)]
          , validRange = Interval (LowerBound (Finite (POSIXTime (deadline + 5))) True) (UpperBound PosInf True)
          }

timeoutCases :: [Case]
timeoutCases =
  [ timeoutCase "TimeoutChallenge slashes a full pool" Accept timeoutTx
  , timeoutCase "TimeoutChallenge two tranches, a Withdrawing pool short of the penalty, refund second" Accept timeoutTwo
  , timeoutCase "TimeoutChallenge of a pool at its floor, the challenger paying the fee" Accept (timeoutWith oneTranche bonded poolFloor challengerFee)
  , timeoutCase "TimeoutChallenge of a pool below its floor, the challenger paying the fee" Accept (timeoutWith oneTranche bonded (poolFloor - 1_000_000) challengerFee)
  , timeoutCase "TimeoutChallenge with the penalty as the whole fee" Accept (timeoutWith oneTranche bonded fullPool penalty)
  , timeoutCase "TimeoutChallenge challenger fee at the maximum" Accept (timeoutWith oneTranche bonded fullPool (penalty + 1_200_000))
  , timeoutCase "TimeoutChallenge with a burn outside the operator directories" Accept timeoutTx {mint = timeoutTx.mint <> [(otherCs, tok "x", -1)]}
  , -- The mint redeemer
    timeoutCase "TimeoutChallenge redeemer is a CloseChallenge" Reject (withTimeoutR (Constr 2 [I 0, I 0, I 0, I 1, I 2, I 2, I 0]) timeoutTx)
  , timeoutCase
      "TimeoutChallenge redeemer under another policy, the availability one a CloseChallenge"
      Reject
      ( withTimeoutR
          (Constr 2 [I 0, I 0, I 0, I 1, I 2, I 2, I 0])
          timeoutTx
            { mint = timeoutTx.mint <> [(otherCs, tok "x", -1)]
            , redeemers = (Minting otherCs, honestR) : timeoutTx.redeemers
            }
      )
  , -- Time
    timeoutCase "TimeoutChallenge one millisecond before the deadline" Reject timeoutTx {validRange = closedRange (deadline - 1) (deadline + 1_000)}
  , timeoutCase "TimeoutChallenge exclusive lower bound one before the deadline" Accept timeoutTx {validRange = Interval (LowerBound (Finite (POSIXTime (deadline - 1))) False) (UpperBound (Finite (POSIXTime (deadline + 1_000))) False)}
  , timeoutCase "TimeoutChallenge with no lower bound" Reject timeoutTx {validRange = Interval (LowerBound NegInf True) (UpperBound (Finite (POSIXTime (deadline + 1_000))) False)}
  , -- Fees
    timeoutCase "TimeoutChallenge fee zero" Reject (timeoutWith oneTranche bonded poolFloor 0)
  , timeoutCase "TimeoutChallenge fee short of the penalty" Reject (timeoutWith oneTranche bonded fullPool (penalty - 1))
  , timeoutCase "TimeoutChallenge challenger fee over the maximum" Reject (timeoutWith oneTranche bonded fullPool (penalty + 1_200_001))
  , timeoutCase
      "TimeoutChallenge challenger fee over the remaining lovelace"
      Reject
      ( withRefund (100_000 - challengerFee + recordLovelace + daBond - penalty) $
          onInput (ref 1) (const (terminalOut (setField 8 (I 100_000) honestTerminal))) timeoutTx
      )
  , timeoutCase
      "TimeoutChallenge challenger fee equal to the remaining lovelace"
      Accept
      ( withRefund (recordLovelace + daBond - penalty) $
          onInput (ref 1) (const (terminalOut (setField 8 (I challengerFee) honestTerminal))) timeoutTx
      )
  , -- The record and terminal
    timeoutCase "TimeoutChallenge record and terminal indices alike" Reject (withTimeoutR (timeoutR 0 1 1 5 3 1 0) timeoutTx)
  , timeoutCase "TimeoutChallenge record without its token" Reject (onInput (ref 0) (withValue (adaValue recordLovelace)) timeoutTx)
  , timeoutCase "TimeoutChallenge record at another script" (ProvenRedundant s6) (onInput (ref 0) (withAddress (scriptAddr otherH)) timeoutTx)
  , timeoutCase
      "TimeoutChallenge record deadline other than the terminal's"
      (ProvenRedundant s6)
      (onInput (ref 0) (withDatum (setField 4 (I (deadline - 1)) (recordDatum oneTranche))) timeoutTx)
  , timeoutCase
      "TimeoutChallenge commitment not canonical"
      (ProvenRedundant s6)
      (timeoutWith (setField 0 (I 2) oneTranche) bonded fullPool (penalty + challengerFee))
  , timeoutCase "TimeoutChallenge terminal with no timed-out tranche" Reject (timeoutTerminal (setField 5 false))
  , timeoutCase "TimeoutChallenge terminal with another deadline" (ProvenRedundant s6) (timeoutTerminal (setField 6 (I (deadline - 1))))
  , timeoutCase "TimeoutChallenge terminal with a tranche left" Reject (timeoutTerminal (setField 3 (I 0)))
  , timeoutCase "TimeoutChallenge terminal of another challenger" (ProvenRedundant s6) (timeoutTerminal (setField 7 (B otherH)))
  , timeoutCase "TimeoutChallenge terminal of another header" (ProvenRedundant s6) (timeoutTerminal (setField 1 (B (bs 28 0x5d))))
  , timeoutCase "TimeoutChallenge terminal with a reference script" (ProvenRedundant s6) (onInput (ref 1) withScript timeoutTx)
  , timeoutCase "TimeoutChallenge terminal one lovelace over its datum" (ProvenRedundant s6) (onInput (ref 1) (withValue (value (remaining + 1) [(availCs, tok terminalName, 1)])) timeoutTx)
  , timeoutCase "TimeoutChallenge terminal with an extra token" Reject (onInput (ref 1) (withValue (value remaining [(availCs, tok terminalName, 1), (otherCs, tok "x", 1)])) timeoutTx)
  , timeoutCase "TimeoutChallenge terminal token not burned" Reject timeoutTx {mint = [(sqCs, tok descendantName, -1), (availCs, tok challengeName, -1)]}
  , -- Operator directories
    timeoutCase "TimeoutChallenge burns under the registered operators" Reject timeoutTx {mint = timeoutTx.mint <> [(cs registeredH, tok "node", -1)]}
  , timeoutCase "TimeoutChallenge burns under the active operators" Reject timeoutTx {mint = timeoutTx.mint <> [(cs activeH, tok "node", -1)]}
  , timeoutCase "TimeoutChallenge mints under the retired operators" Reject timeoutTx {mint = timeoutTx.mint <> [(cs retiredH, tok "node", 1)]}
  , -- The pool
    timeoutCase "TimeoutChallenge pool index is the record's" Reject (withTimeoutR (timeoutR 0 0 1 5 0 1 0) timeoutTx)
  , timeoutCase "TimeoutChallenge pool index is the terminal's" Reject (withTimeoutR (timeoutR 0 0 1 5 1 1 0) timeoutTx)
  , timeoutCase "TimeoutChallenge pool output is the refund" Reject (withTimeoutR (timeoutR 0 0 1 5 3 0 0) timeoutTx)
  , timeoutCase "TimeoutChallenge pool input without the NFT" Reject (onInput (ref 3) (withValue (adaValue fullPool)) timeoutTx)
  , timeoutCase "TimeoutChallenge pool input index -1" Reject (withTimeoutR (timeoutR 0 0 1 5 (-1) 1 0) timeoutTx)
  , timeoutCase "TimeoutChallenge pool input index past the end" Reject (withTimeoutR (timeoutR 0 0 1 5 5 1 0) timeoutTx)
  , timeoutCase "TimeoutChallenge pool output index -1" Reject (withTimeoutR (timeoutR 0 0 1 5 3 (-1) 0) timeoutTx)
  , timeoutCase "TimeoutChallenge refund index -1" Reject (withTimeoutR (timeoutR 0 0 1 5 3 1 (-1)) timeoutTx)
  , timeoutCase "TimeoutChallenge hub index -1" Reject (withTimeoutR (timeoutR (-1) 0 1 5 3 1 0) timeoutTx)
  , timeoutCase
      "TimeoutChallenge pool NFT at another script"
      (ProvenRedundant "S2: the pool NFT only ever sits at Script(pool), so its payment credential is not checked again")
      (onOutput 1 (withAddress (scriptAddr otherH)) (onInput (ref 3) (withAddress (scriptAddr otherH)) timeoutTx))
  , timeoutCase "TimeoutChallenge pool datum by hash" Reject (onOutput 1 byHash (onInput (ref 3) byHash timeoutTx))
  , timeoutCase "TimeoutChallenge slashed pool at another address" (ProvenRedundant s2CoExec) (onOutput 1 (withAddress (scriptAddr otherH)) timeoutTx)
  , timeoutCase "TimeoutChallenge slashed pool with another datum" Reject (onOutput 1 (withDatum withdrawing) timeoutTx)
  , timeoutCase "TimeoutChallenge Withdrawing pool with another unlock time" Reject (onOutput 0 (withDatum (Constr 1 [I 6])) timeoutTwo)
  , timeoutCase "TimeoutChallenge Withdrawing pool written as Bonded" Reject (onOutput 0 (withDatum bonded) timeoutTwo)
  , timeoutCase "TimeoutChallenge Withdrawing pool with an extra field" Reject (onOutput 0 (withDatum (Constr 1 [I 5, I 0])) timeoutTwo)
  , timeoutCase "TimeoutChallenge Bonded pool written with a field" Reject (onOutput 1 (withDatum (Constr 0 [I 0])) timeoutTx)
  , timeoutCase "TimeoutChallenge slashed pool datum by hash" Reject (onOutput 1 byHash timeoutTx)
  , timeoutCase "TimeoutChallenge slashed pool with a reference script" (ProvenRedundant s2CoExec) (onOutput 1 withScript timeoutTx)
  , timeoutCase "TimeoutChallenge slashed pool one lovelace over" Reject (onOutput 1 (const (poolOut bonded (fullPool - daBond + 1))) timeoutTx)
  , timeoutCase "TimeoutChallenge slashed pool with a second token" Reject (onOutput 1 (withValue (value (fullPool - daBond) [(poolCs, tok "MIDGARD_DA_BOND_POOL", 1), (otherCs, tok "x", 1)])) timeoutTx)
  , timeoutCase "TimeoutChallenge slashed pool without the NFT" Reject (onOutput 1 (withValue (adaValue (fullPool - daBond))) timeoutTx)
  , timeoutCase "TimeoutChallenge pool output index past the end" Reject (withTimeoutR (timeoutR 0 0 1 5 3 3 0) timeoutTx)
  , -- The state queue's redeemer
    timeoutCase "TimeoutChallenge removal of another header" Reject (withRemoveR (removeR descendantHash challengeName) timeoutTx)
  , timeoutCase "TimeoutChallenge removal under another challenge" Reject (withRemoveR (removeR headerHash terminalName) timeoutTx)
  , timeoutCase "TimeoutChallenge state-queue redeemer is a fraud removal" Reject (withRemoveR (Constr 3 [I 0, B headerHash, B challengeName, I 0, I 0, I 0]) timeoutTx)
  , timeoutCase "TimeoutChallenge state-queue redeemer index names a spend redeemer" Reject (withTimeoutR (timeoutR 0 0 1 2 3 1 0) timeoutTx)
  , timeoutCase
      "TimeoutChallenge state-queue redeemer index names another policy's removal"
      Reject
      ( withTimeoutR
          (timeoutR 0 0 1 6 3 1 0)
          timeoutTx
            { mint = timeoutTx.mint <> [(otherCs, tok "x", -1)]
            , redeemers = (Minting otherCs, removeR headerHash challengeName) : timeoutTx.redeemers
            }
      )
  , timeoutCase "TimeoutChallenge state-queue redeemer index -1" Reject (withTimeoutR (timeoutR 0 0 1 (-1) 3 1 0) timeoutTx)
  , timeoutCase "TimeoutChallenge state-queue redeemer index past the end" Reject (withTimeoutR (timeoutR 0 0 1 8 3 1 0) timeoutTx)
  , -- The node (S6 + C3: pboundRemoval forces state_queue.mint + remove_unavailable to authenticate the unique spent challenged node)
    timeoutCase "TimeoutChallenge no input holds the node" (ProvenRedundant s6C3) (onInput (ref 2) (withValue (adaValue 3_000_000)) timeoutTx)
  , timeoutCase
      "TimeoutChallenge two inputs hold the node"
      (ProvenRedundant s6C3)
      (onInput (ref 4) (withValue (value 3_000_000 [(sqCs, tok nodeName, 1)])) timeoutTx)
  , timeoutCase "TimeoutChallenge node of another commitment" (ProvenRedundant s6C3) (onInput (ref 2) (withDatum (nodeDatum twoTranches (challenged oneTranche) none)) timeoutTx)
  , timeoutCase "TimeoutChallenge node challenged by another challenge" (ProvenRedundant s6C3) (onInput (ref 2) (withDatum (nodeDatum oneTranche (some (Constr 0 [B ("DACH" <> bs 28 0xc5)])) none)) timeoutTx)
  , timeoutCase "TimeoutChallenge node not challenged" (ProvenRedundant s6C3) (onInput (ref 2) (withDatum (nodeDatum oneTranche none none)) timeoutTx)
  , timeoutCase "TimeoutChallenge node published" (ProvenRedundant s6C3) (onInput (ref 2) (withDatum (nodeDatum oneTranche (some (Constr 1 [B challengeName])) none)) timeoutTx)
  , timeoutCase "TimeoutChallenge node is the root" (ProvenRedundant s6C3) (onInput (ref 2) (withDatum (Constr 0 [Constr 0 [Constr 0 [I 0, I 0, B (commitmentHash oneTranche), challenged oneTranche]], none])) timeoutTx)
  , timeoutCase "TimeoutChallenge node held by an input of another policy" (ProvenRedundant s6C3) (onInput (ref 2) (withValue (value 3_000_000 [(otherCs, tok nodeName, 1)])) timeoutTx)
  , -- The hub oracle
    timeoutCase "TimeoutChallenge hub reference without the hub token" Reject timeoutTx {referenceInputs = [TxInInfo hubRef (TxOut (scriptAddr hubH) (adaValue 2_000_000) (inline hubDatum) Nothing)]}
  , timeoutCase "TimeoutChallenge hub index past the end" Reject (withTimeoutR (timeoutR 1 0 1 5 3 1 0) timeoutTx)
  , timeoutCase "TimeoutChallenge hub naming another state queue" Reject timeoutTx {referenceInputs = [hubRefIn (setField 4 (B otherH) hubDatum)]}
  , -- The challenger's output
    timeoutCase "TimeoutChallenge refund one lovelace short" Reject (withRefund (honestRefund - 1) timeoutTx)
  , timeoutCase "TimeoutChallenge refund without the payout" Reject (withRefund (remaining - challengerFee + recordLovelace) timeoutTx)
  , timeoutCase "TimeoutChallenge refund to another key" Reject (onOutput 0 (withAddress wallet) timeoutTx)
  , timeoutCase "TimeoutChallenge refund with a datum" Reject (onOutput 0 (withDatum (I 0)) timeoutTx)
  , timeoutCase "TimeoutChallenge second output to the challenger" Reject timeoutTx {outputs = timeoutTx.outputs <> [refundOut 1_000_000]}
  , timeoutCase
      "TimeoutChallenge second output to the challenger's staked address"
      Accept
      timeoutTx {outputs = timeoutTx.outputs <> [TxOut (Address (PubKeyCredential (PubKeyHash (toBuiltin challengerKey))) (Just (StakingHash (PubKeyCredential (PubKeyHash (toBuiltin walletKey)))))) (adaValue 1_000_000) NoOutputDatum Nothing]}
  , timeoutCase "TimeoutChallenge refund index past the end" Reject (withTimeoutR (timeoutR 0 0 1 5 3 1 3) timeoutTx)
  , -- Shape
    timeoutCase
      "TimeoutChallenge yield redeemer with a field"
      (ShapeOnly "the yield redeemer is read by nothing: this yield reads the availability mint redeemer, and no other script reads a rewarding redeemer")
      (withRedeemer (Rewarding yieldCred) (Constr 0 [I 7]) timeoutTx)
  , timeoutCase
      "TimeoutChallenge with an extra field"
      (ShapeOnly "the yield reads the constructor and fields 1 to 7 and checks what they name; the availability policy reads fields 0, 2 and 3; a trailing field is read by nothing")
      (withTimeoutR (extraField honestR) timeoutTx)
  , timeoutCase
      "TimeoutChallenge state-queue redeemer with an extra field"
      (ShapeOnly "the yield reads the constructor and the header and challenge names and checks them; the state queue and its removal yield read fields 0 to 3 by position; a trailing field is read by nothing")
      (withRemoveR (extraField (removeR headerHash challengeName)) timeoutTx)
  , timeoutCase
      "TimeoutChallenge record opening time of the wrong kind"
      (ShapeOnly "the timeout reads the record's commitment, challenge, challenger and deadline; its opening time is read by nothing and the record is burned")
      (onInput (ref 0) (withDatum (setField 3 (B "x") (recordDatum oneTranche))) timeoutTx)
  , timeoutCase
      "TimeoutChallenge terminal detached flag of the wrong kind"
      (ShapeOnly "the timeout reads neither the folded accumulator nor the detached flag of the terminal; the terminal is burned")
      (timeoutTerminal (setField 4 (I 0) . setField 9 (I 0)))
  , timeoutCase
      "TimeoutChallenge hub datum with an extra field"
      (ShapeOnly "the hub oracle UTxO is authenticated by its token and its fields 0, 1, 2 and 4 are read and used; a trailing field changes no field read")
      timeoutTx {referenceInputs = [hubRefIn (extraField hubDatum)]}
  , timeoutCase
      "TimeoutChallenge node element with a third field"
      (ShapeOnly "the node's commitment hash and status are read and checked; the node is not written here, and the removal writes the element in exactly two fields")
      (onInput (ref 2) (withDatum (extraField (nodeDatum oneTranche (challenged oneTranche) (some (B descendantHash))))) timeoutTx)
  ]

s6, s2CoExec, s6C3 :: String
s6 = "S6: DACH/DACT availability-challenge tokens are minted once by OpenChallenge with canonical metadata, script address, no reference script, and exact lovelace preserved across transitions (docs/cross-validator-facts.md)"
s2CoExec = "S2 co-execution: spending the pool NFT forces da_bond_pool.spend (L15, L17), whose every arm checks pcontinuing (pscriptUnstaked, pnoReferenceScript, pisOnlyAsset) on the continuing pool output (docs/cross-validator-facts.md)"
s6C3 = "S6 + C3: pboundRemoval forces state_queue.mint and state_queue_yields.remove_unavailable to authenticate the unique spent block node carrying Some(Challenged { name }), written only by OpenChallenge after hashing record.commitment (docs/cross-validator-facts.md)"

purposeCases :: [Case]
purposeCases =
  [ Case {name = "minting purpose", params = timeoutParams, scriptContext = mintingContext timeoutTx availCs, expect = Reject}
  , Case {name = "spending purpose", params = timeoutParams, scriptContext = spendingContext timeoutTx (ref 0), expect = Reject}
  , Case
      { name = "certifying purpose"
      , params = timeoutParams
      , scriptContext =
          let cert = TxCertRegStaking yieldCred Nothing
           in certifyingContext (timeoutTx {certs = [cert], redeemers = (Certifying 0 cert, yieldR) : timeoutTx.redeemers}) 0
      , expect = Reject
      }
  ]
