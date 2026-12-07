/-
<?why> authenticate each user with a revocable server issued key
<?what> key issuance storage and bearer credentials
<?how> check token grammar secret hashes and observable disclosures
-/

namespace Keys

abbrev UserId := String

abbrev TokenComponent := String

abbrev KeyId := TokenComponent

abbrev Secret := String

abbrev SHA256Digest := Vector UInt8 32

abbrev AuthorizationHeader := String

abbrev OutputText := String

structure KeyRecord where
  keyId : KeyId
  owner : UserId
  sha256OfSecret : SHA256Digest
  revoked : Bool

inductive SecretSource where
  | createCommandCSPRNG | operatorInput | otherGenerator
  deriving DecidableEq

inductive KeyEvent where
  | generatedSecret (source : SecretSource) (secret : Secret)
  | issuanceDisplay (secret : Secret)
  | log (text : OutputText)
  | error (text : OutputText)
  | output (text : OutputText)

/-<proposition>both token components are nonempty lowercase ascii letters and digits-/
def TokenPart (part : TokenComponent) : Prop :=
  let allowed : Char → Prop := fun char => ('a' ≤ char ∧ char ≤ 'z') ∨ ('0' ≤ char ∧ char ≤ '9')
  let nonempty : Prop := part ≠ ""
  let alphabet : Prop := ∀ char ∈ part.toList, allowed char
  nonempty ∧ alphabet

/-<proposition>the authorization header uses the judge bearer token format-/
def BearerHeader (header : AuthorizationHeader) (keyId : KeyId) (secret : Secret) : Prop :=
  let syntaxMatches : Prop := header = "Bearer judge_sk_" ++ keyId ++ "_" ++ secret
  syntaxMatches ∧ TokenPart keyId ∧ TokenPart secret

/-<proposition>create generates forty secure random token characters stores their sha256 digest and displays once-/
def OperatorKeyCreation (keysBeforeCreation : KeyId → Option KeyRecord) (key : KeyRecord) (owner : UserId) (secret : Secret)
    (sha256 : Secret → SHA256Digest) (events : List KeyEvent) : Prop :=
  let issued : Prop := key.owner = owner ∧ key.revoked = false
  let valid : Prop := TokenPart key.keyId ∧ TokenPart secret
  let secretLength : Prop := secret.length = 40
  let displays : List Secret := events.filterMap fun event => match event with
    | .issuanceDisplay value => some value
    | _ => none
  let generationAndDisplay : List KeyEvent := events.filter fun event => match event with
    | .generatedSecret _ _ | .issuanceDisplay _ => true
    | _ => false
  let generatedHere : Prop := generationAndDisplay =
    [.generatedSecret .createCommandCSPRNG secret, .issuanceDisplay secret]
  let unused : Prop := keysBeforeCreation key.keyId = none
  let storedHash : Prop := key.sha256OfSecret = sha256 secret
  let shownOnce : Prop := displays = [secret]
  unused ∧ issued ∧ valid ∧ secretLength ∧ generatedHere ∧ storedHash ∧ shownOnce

/-<proposition>operator revocation disables only the selected key-/
def OperatorKeyRevocation (keyId : KeyId) (keyBefore keyAfter : KeyRecord) : Prop :=
  keyBefore.keyId = keyId ∧ keyAfter = { keyBefore with revoked := true }

/-<proposition>keys are absent from logs errors and all outputs apart from the issuance display-/
def SecretHandling (events : List KeyEvent) (apiSecrets : List Secret) (providerKey : Secret) : Prop :=
  let ordinary : List OutputText := events.filterMap fun event => match event with
    | .log text | .error text | .output text => some text
    | .generatedSecret _ _ | .issuanceDisplay _ => none
  ∀ output ∈ ordinary, ∀ key ∈ providerKey :: apiSecrets, output.contains key = false

/-<proposition>derive identity exclusively from a matching active bearer key-/
def Authenticated (header : Option AuthorizationHeader) (lookup : KeyId → Option KeyRecord)
    (sha256 : Secret → SHA256Digest) (owner : UserId) : Prop :=
  let active : KeyRecord → Secret → Prop := fun key secret =>
    key.revoked = false ∧ key.sha256OfSecret = sha256 secret
  let bearer : KeyRecord → Secret → Prop := fun key secret =>
    ∃ value, header = some value ∧ BearerHeader value key.keyId secret
  let ownedKey : KeyRecord → Prop := fun key => lookup key.keyId = some key ∧ owner = key.owner
  let matchesCredential : KeyRecord → Secret → Prop := fun key secret => ownedKey key ∧ active key secret ∧ bearer key secret
  ∃ key secret, matchesCredential key secret

/-<proposition>authentication precedes every route and supplies its only user identity-/
def RequestIdentity (header : Option AuthorizationHeader) (lookup : KeyId → Option KeyRecord)
    (sha256 : Secret → SHA256Digest) (authenticatedUser : Option UserId) : Prop :=
  ∀ owner, authenticatedUser = some owner ↔ Authenticated header lookup sha256 owner

end Keys
