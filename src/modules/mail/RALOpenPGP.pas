/// OpenPGP (RFC 4880, RFC 6637) and PGP/MIME (RFC 3156): keys, signatures, encryption.
unit RALOpenPGP;

{$I ..\..\core\PascalRAL.inc}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

interface

uses
  Classes, SysUtils, SyncObjs,
  RALTypes, RALConsts, RALTools, RALBase64, RALCustomObjects, RALExceptions,
  RALBigInt, RALASN1, RALRSA, RALX509, RALHashBase, RALSHA1, RALSHA2_32, RALSHA2_64,
  RALEd25519, RALCurve25519, RALCurve448, RALEd448, RALCompress, RALCompressZLib, RALSMIME,
  RALMailMIME;

const
  /// The public key algorithm id of RSA (encrypt and sign).
  PGP_ALGO_RSA = 1;
  /// The public key algorithm id of ECDH (RFC 6637), used here with Curve25519.
  PGP_ALGO_ECDH = 18;
  /// The public key algorithm id of EdDSA (GnuPG legacy form), used with Ed25519.
  PGP_ALGO_EDDSA = 22;
  /// The MaxDecompressedSize a TRALOpenPGP starts with: 256 MB.
  RALPGPDefaultMaxDecompressedSize = 268435456;

type
  /// Error reading, writing or using OpenPGP data.
  ERALOpenPGP = class(ERALException);

  /// One OpenPGP packet.
  TRALPGPPacket = record
    /// The packet tag (1 to 63).
    Tag: Byte;
    /// The body, with partial lengths already joined.
    Body: TBytes;
  end;

  /// A sequence of packets.
  TRALPGPPackets = array of TRALPGPPacket;

  /// One packet of a certificate, kept as read; key packets are written from their key.
  TRALPGPNode = record
    /// The index of the key in the certificate, or -1 for a packet kept as it is.
    KeyIdx: IntegerRAL;
    /// The packet body (empty for a key).
    Body: TBytes;
    /// The packet tag.
    Tag: Byte;
  end;

  /// The OpenPGP version of the keys a keyring generates.
  TRALPGPKeyVersion = (
    /// Version 4 keys (RFC 4880): what GnuPG 2.4 reads. The default.
    pkv4,
    /// Version 6 keys (RFC 9580): native Ed25519, X25519, Ed448 and X448.
    pkv6
  );

  /// The kind of key GenerateKey makes.
  TRALPGPKeyKind = (
    /// Ed25519 to sign and Curve25519 to encrypt (RFC 4880 or RFC 9580 by KeyVersion).
    pkkEd25519,
    { Ed25519 with an ML-KEM-768 + X25519 encryption subkey; with KeyVersion pkv6 the primary
      key is ML-DSA-65 + Ed25519 too (RFC 9980). }
    pkkEd25519PostQuantum,
    /// Ed448 to sign and X448 to encrypt (version 6 only).
    pkkEd448,
    /// ML-DSA-87 + Ed448 and ML-KEM-1024 + X448 (RFC 9980, version 6 only).
    pkkEd448PostQuantum,
    /// SLH-DSA-SHAKE-128s with an ML-KEM-768 + X25519 subkey (version 6 only).
    pkkSLHDSA128s,
    /// SLH-DSA-SHAKE-128f with an ML-KEM-768 + X25519 subkey (version 6 only).
    pkkSLHDSA128f,
    /// SLH-DSA-SHAKE-256s with an ML-KEM-1024 + X448 subkey (version 6 only).
    pkkSLHDSA256s,
    /// RSA 3072 (version 4 only).
    pkkRSA
  );

  /// The content encryption algorithm Encrypt uses.
  TRALPGPCipher = (
    /// AES-256 (the default).
    pgcAES256,
    /// AES-128.
    pgcAES128
  );

  /// Which encrypted data packet Encrypt writes.
  TRALPGPFormat = (
    /// Version 2 (AEAD) when every recipient key is a version 6 key, else version 1.
    pgfAuto,
    /// Version 1: CFB with a SHA-1 MDC, what GnuPG 2.4 reads.
    pgfSEIPD1,
    /// Version 2 (RFC 9580): chunked AEAD.
    pgfSEIPD2
  );

  /// The AEAD mode of a version 2 encrypted data packet and of a version 6 SKESK.
  TRALPGPAEADMode = (
    /// OCB (RFC 9580 mandatory to implement).
    pgaOCB,
    /// EAX.
    pgaEAX,
    /// GCM.
    pgaGCM
  );

  { What opening a message found: the layers, the verdict on the signature and who
    signed. }
  TRALPGPInfo = record
    /// The content algorithm, 'aes256' for instance; empty when not encrypted.
    ContentCipher: StringRAL;
    /// The message was encrypted.
    Encrypted: Boolean;
    /// Why the signature was refused or the message is not valid; empty when all is well.
    Error: StringRAL;
    /// The hash of the signature, 'SHA256' for instance.
    HashAlgorithm: StringRAL;
    /// The signer's key had expired when it signed.
    KeyExpired: Boolean;
    /// The signer's key was revoked.
    KeyRevoked: Boolean;
    /// The message was signed.
    Signed: Boolean;
    /// The signature matches the content (the key may still be expired or revoked).
    SignatureValid: Boolean;
    /// The e-mail address of the signer's user ID.
    SignerEmail: StringRAL;
    /// The fingerprint (hexadecimal) of the key that signed.
    SignerFingerprint: StringRAL;
    /// The key ID (hexadecimal, 16 digits) the signature names.
    SignerKeyID: StringRAL;
    /// The signer's key is in the keyring.
    SignerKnown: Boolean;
    /// The first user ID of the signer's certificate.
    SignerUserID: StringRAL;
    /// The signature creation time in UTC; 0 when absent.
    SigningTime: TDateTime;
    { The message is signed, the signature checks and the key was neither expired nor
      revoked. }
    Valid: Boolean;
  end;

  /// One key (primary or subkey) of a certificate: public, and secret when known.
  TRALPGPKey = class
  private
    FAlgorithm: Byte;
    /// Creation time as a Unix timestamp.
    FCreated: Cardinal;
    /// RSA private exponent, big-endian.
    FD: TBytes;
    /// RSA public exponent, big-endian.
    FE: TBytes;
    /// Seconds after the creation time at which the key expires; 0 = never.
    FExpire: Int64RAL;
    /// The 20-byte v4 fingerprint.
    FFingerprint: TBytes;
    /// Key flags of the newest self-signature (bits 1, 2, 4, 8); -1 = unknown.
    FFlags: IntegerRAL;
    FIsSub: Boolean;
    /// ECDH KDF hash algorithm.
    FKDFHash: Byte;
    /// ECDH key wrap cipher algorithm.
    FKDFSym: Byte;
    FKEMPublic: TBytes;
    FKEMSeed: TBytes;
    /// RSA modulus, big-endian.
    FN: TBytes;
    /// RSA prime p (the smaller one), big-endian.
    FP: TBytes;
    /// The 32-byte public point of an Ed25519 or Curve25519 key.
    FPoint: TBytes;
    /// The body of the public key packet.
    FPublicBody: TBytes;
    /// RSA prime q, big-endian.
    FQ: TBytes;
    FRevoked: Boolean;
    /// The RSA key (public only until the secret part is unlocked).
    FRSA: TRALRSAKey;
    /// What follows the public part in a secret key packet; empty for a public key.
    FSecretTail: TBytes;
    /// The Ed25519 seed or the Curve25519 scalar (little-endian) once unlocked.
    FSeed: TBytes;
    { Whether the key may sign at all: the primary key, or a subkey whose
      binding carries a primary key binding signature it made (RFC 4880
      5.2.1, 0x19). }
    FSignOK: Boolean;
    /// Creation time of the signature whose flags and expiry were applied.
    FSigTime: Cardinal;
    /// RSA u = p^-1 mod q, big-endian.
    FU: TBytes;
    /// Whether the secret numbers are loaded.
    FUnlocked: Boolean;
    /// The key packet version: 4 or 6.
    FVersion: Byte;

    /// Builds the RSA key from the parts read or generated.
    procedure BuildRSA;
    /// Writes the public key body and the fingerprint from the fields.
    procedure Compose;
    function GetCanEncrypt: Boolean;
    function GetCanSign: Boolean;
    function GetCreated: TDateTime;
    function GetFingerprint: StringRAL;
    function GetHasSecret: Boolean;
    function GetIsLocked: Boolean;
    function GetKeyID: StringRAL;
    /// Reads the secret numbers from the decrypted secret part.
    procedure LoadMaterial(const APlain: TBytes);
    /// The secret numbers as the secret part holds them.
    function MaterialBytes: TBytes;
    /// Reads a key packet body; raises when the key is not supported.
    procedure Parse(const ABody: TBytes; AIsSub, AWithSecret: Boolean);
    /// Re-encrypts the secret part with a passphrase (empty = none); unlocked keys only.
    procedure Protect(const APassphrase: StringRAL);
    /// Decrypts an AEAD-protected secret part (S2K usage 253) and returns the key material.
    function UnlockAEAD(const APassphrase: StringRAL): TBytes;
  public
    destructor Destroy; override;

    { Whether the key had expired at a moment (UTC); 0 = now. Only the key's own
      expiry counts; the certificate checks its primary key too. }
    function Expired(AWhen: TDateTime = 0): Boolean;
    { Decrypts the secret part with the passphrase; raises when it is wrong. A key
      that is not protected loads with any passphrase. }
    procedure Unlock(const APassphrase: StringRAL);

    /// The public key algorithm id: PGP_ALGO_RSA, PGP_ALGO_ECDH or PGP_ALGO_EDDSA.
    property Algorithm: Byte read FAlgorithm;
    /// The key can be a recipient's encryption key.
    property CanEncrypt: Boolean read GetCanEncrypt;
    { The key can sign: its algorithm signs, its flags allow it and, for a
      subkey, its binding carries the subkey's own back signature. }
    property CanSign: Boolean read GetCanSign;
    /// When the key was created (UTC).
    property Created: TDateTime read GetCreated;
    /// The fingerprint in hexadecimal (40 digits, 64 for a version 6 key).
    property Fingerprint: StringRAL read GetFingerprint;
    /// The secret part is present (protected or not).
    property HasSecret: Boolean read GetHasSecret;
    /// The secret part is present and not yet unlocked.
    property IsLocked: Boolean read GetIsLocked;
    /// The key is a subkey.
    property IsSubkey: Boolean read FIsSub;
    /// The long key ID in hexadecimal (16 digits).
    property KeyID: StringRAL read GetKeyID;
    /// A revocation signature was found for the key.
    property Revoked: Boolean read FRevoked;
  end;

  /// A certificate: a primary key, its subkeys and its user IDs, as a keyring keeps them.
  TRALPGPCert = class
  private
    /// The keys, primary first.
    FKeys: TList;
    /// The packets in order.
    FNodes: array of TRALPGPNode;
    FUserIDs: TStringList;

    /// Adds a key as the next packet.
    function AddKey(AKey: TRALPGPKey): IntegerRAL;
    /// Adds a packet kept as it is.
    procedure AddNode(ATag: Byte; const ABody: TBytes);
    function GetEmail: StringRAL;
    function GetFingerprint: StringRAL;
    function GetHasSecret: Boolean;
    function GetIsLocked: Boolean;
    function GetKey(AIndex: IntegerRAL): TRALPGPKey;
    function GetKeyCount: IntegerRAL;
    function GetKeyID: StringRAL;
    function GetPrimary: TRALPGPKey;
    /// Reads the packets APackets[AFrom..ATo] of one certificate.
    procedure Load(const APackets: TRALPGPPackets; AFrom, ATo: IntegerRAL);
    /// The packets, secret keys written as such when ASecret.
    function PacketBytes(ASecret: Boolean): TBytes;
  public
    constructor Create;
    destructor Destroy; override;

    /// The key to encrypt to: a usable subkey, else the primary key; nil when none.
    function EncryptionKey: TRALPGPKey;
    { The key with that long key ID (8 bytes) among the primary key and the subkeys; nil
      when none. }
    function FindKey(const AKeyID: TBytes): TRALPGPKey;
    /// Whether one user ID carries exactly this e-mail address (case is ignored).
    function HasEmail(const AEmail: StringRAL): Boolean;
    { Whether the text names the certificate: a fingerprint, a long or short key ID
      (hexadecimal, spaces and 0x ignored) or a part of a user ID. }
    function MatchesID(const AID: StringRAL): Boolean;
    { Protects every unlocked secret key with the passphrase (empty = no protection):
      the exported secret key is then written that way. }
    procedure Protect(const APassphrase: StringRAL);
    /// The public key as binary packets.
    function PublicBytes: TBytes;
    /// The public key as an ASCII armored block that GnuPG imports.
    function PublicText: StringRAL;
    /// The secret key as binary packets; raises when there is none.
    function SecretBytes: TBytes;
    /// The secret key as an ASCII armored block that GnuPG imports.
    function SecretText: StringRAL;
    /// The key to sign with (it needs its secret part); nil when there is none.
    function SigningKey: TRALPGPKey;
    /// Unlocks every secret key with the passphrase.
    procedure Unlock(const APassphrase: StringRAL);

    /// The first e-mail address among the user IDs.
    property Email: StringRAL read GetEmail;
    /// The fingerprint of the primary key (hexadecimal).
    property Fingerprint: StringRAL read GetFingerprint;
    /// A secret key is present.
    property HasSecret: Boolean read GetHasSecret;
    /// A secret key is present and not yet unlocked.
    property IsLocked: Boolean read GetIsLocked;
    /// How many keys the certificate has.
    property KeyCount: IntegerRAL read GetKeyCount;
    /// The long key ID of the primary key (hexadecimal).
    property KeyID: StringRAL read GetKeyID;
    /// The primary key and then the subkeys.
    property Keys[AIndex: IntegerRAL]: TRALPGPKey read GetKey;
    /// The primary key.
    property Primary: TRALPGPKey read GetPrimary;
    /// The user IDs, UTF-8.
    property UserIDs: TStringList read FUserIDs;
  end;

  /// An array of certificates.
  TRALPGPCerts = array of TRALPGPCert;

  /// An array of keys.
  TRALPGPKeys = array of TRALPGPKey;

  { The certificates a program knows: imports public and secret keys (armored or binary),
    finds them, and generates new ones. It owns what it holds. }
  TRALPGPKeyRing = class
  private
    /// The certificates.
    FCerts: TList;

    /// Adds a parsed certificate, or merges it into a duplicate; False when dropped.
    function Add(ACert: TRALPGPCert): Boolean;
    function GetCount: IntegerRAL;
    function GetItem(AIndex: IntegerRAL): TRALPGPCert;
  public
    constructor Create;
    destructor Destroy; override;

    /// Forgets every certificate.
    procedure Clear;
    /// The first certificate that MatchesID names; nil when none.
    function Find(const AID: StringRAL): TRALPGPCert;
    /// The certificate of a user ID with exactly that e-mail address; nil when none.
    function FindByEmail(const AEmail: StringRAL): TRALPGPCert;
    /// The certificate that holds a key with that long key ID (8 bytes), and the key.
    function FindByKeyID(const AKeyID: TBytes; out AKey: TRALPGPKey): TRALPGPCert;
    { A new certificate with an Ed25519 primary key (certify and sign) and a Curve25519
      subkey (encrypt), kept in the ring. The secret keys are protected by the passphrase
      when it is not empty. APostQuantum makes the subkey an ML-KEM-768 + X25519 key
      (RFC 9980, algorithm 35) instead. }
    function GenerateEd25519(const AUserID: StringRAL;
      const APassphrase: StringRAL = ''; APostQuantum: Boolean = False;
      AKeyVersion: TRALPGPKeyVersion = pkv4): TRALPGPCert;
    { A new version 6 certificate with an Ed448 primary key (certify and sign) and an X448
      subkey (encrypt), kept in the ring. APostQuantum makes them ML-DSA-87 + Ed448 and
      ML-KEM-1024 + X448 (RFC 9980, algorithms 31 and 36). }
    function GenerateEd448(const AUserID: StringRAL;
      const APassphrase: StringRAL = ''; APostQuantum: Boolean = False): TRALPGPCert;
    { A new version 6 certificate with an SLH-DSA primary key (algorithm 32, 33 or 34:
      SHAKE-128s, 128f or 256s) and a post-quantum encryption subkey (ML-KEM-768 + X25519,
      or ML-KEM-1024 + X448 for 34), kept in the ring. }
    function GenerateSLHDSA(const AUserID: StringRAL;
      const APassphrase: StringRAL = ''; AAlgorithm: Byte = 32): TRALPGPCert;
    { A new certificate with an RSA primary key (certify and sign) and an RSA subkey
      (encrypt) of ABits bits, kept in the ring. }
    function GenerateRSA(const AUserID: StringRAL; ABits: IntegerRAL = 3072;
      const APassphrase: StringRAL = ''): TRALPGPCert;
    { Imports the keys of a text: armored blocks (public and private), or binary
      packets. Returns how many certificates were added; one that is already known is
      kept, but gains its secret part from a private import. }
    function Import(const AText: StringRAL): IntegerRAL;
    /// Imports binary packets.
    function ImportBytes(const AData: TBytes): IntegerRAL;
    /// Imports an armored or binary file.
    function ImportFile(const AFileName: string): IntegerRAL;
    /// Removes a certificate and frees it.
    procedure Remove(ACert: TRALPGPCert);

    /// How many certificates the ring holds.
    property Count: IntegerRAL read GetCount;
    /// The certificates in the order they came.
    property Items[AIndex: IntegerRAL]: TRALPGPCert read GetItem; default;
  end;

  { Signs, encrypts, opens and verifies OpenPGP data and PGP/MIME messages (RFC 3156) with
    the keys of its ring: v4 keys with RSA, and Ed25519 with Curve25519, as GnuPG 2.x
    uses. The keys come from the Keys and KeyFile properties (read once, at the first
    use) or are added to KeyRing. }
  TRALOpenPGP = class(TRALComponent)
  private
    FAEAD: TRALPGPAEADMode;
    FCipher: TRALPGPCipher;
    FEncryptToSelf: Boolean;
    FFormat: TRALPGPFormat;
    FPassword: StringRAL;
    FKeyFile: string;
    FKeyKind: TRALPGPKeyKind;
    FKeys: TStrings;
    FKeyVersion: TRALPGPKeyVersion;
    /// Whether Keys and KeyFile are in the ring.
    FLoaded: Boolean;
    /// Guards the loading and the unlocking of keys.
    FLock: TCriticalSection;
    FMaxDecompressedSize: IntegerRAL;
    FPassphrase: StringRAL;
    /// The certificates of the component.
    FRing: TRALPGPKeyRing;
    FSignerKey: StringRAL;

    /// The data as an armored block of that type, or as it is.
    function Armored(const AData: TBytes; const AType: StringRAL; AArmor: Boolean): TBytes;
    /// Drops what was loaded when a setting changes.
    procedure Changed(Sender: TObject);
    /// The OpenPGP message that encrypts the data for the recipients (and the sender).
    function EncryptBytes(const AData: TBytes; const ARecipients: TRALPGPCerts;
      ASign: Boolean): TBytes;
    /// Encrypts a whole message (headers and body) as PGP/MIME.
    function EncryptMessage(const AMessage: TBytes; const ARecipients: TRALPGPCerts;
      ASign: Boolean): TBytes;
    /// Reads the keys of the settings once.
    procedure EnsureLoaded;
    function GetRing: TRALPGPKeyRing;
    /// The recipients named by the addresses of the message.
    function MessageRecipients(AMessage: TRALMailMessage): TRALPGPCerts;
    /// Finds the session key among the PKESK bodies with a secret key of the ring.
    function OpenSession(const APKESK: TRALBytesArray; out ASym: Byte; out AKey: TBytes): Boolean;
    /// Finds the session key among the SKESK bodies with Password.
    function OpenSessionByPassword(const ASKESK: TRALBytesArray; out ASym: Byte;
      out AKey: TBytes): Boolean;
    /// The certificate that signs.
    function OwnCert: TRALPGPCert;
    /// The unlocked key that signs.
    function OwnSigningKey: TRALPGPKey;
    /// The encryption keys of the recipients, and the sender's when EncryptToSelf.
    function RecipientKeys(const ARecipients: TRALPGPCerts): TRALPGPKeys;
    procedure SetKeyFile(const AValue: string);
    procedure SetKeys(AValue: TStrings);
    procedure SetPassphrase(const AValue: StringRAL);
    procedure SetSignerKey(const AValue: StringRAL);
    /// Signs a whole message (headers and body) as PGP/MIME.
    function SignBytes(const AMessage: TBytes): TBytes;
    /// One-pass signature, literal data and signature packets of the data.
    function SignedPackets(const AData: TBytes): TBytes;
    /// Unlocks a key with Passphrase when it is protected.
    procedure UnlockKey(AKey: TRALPGPKey);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    { Decrypts a message (armored or binary) with the secret keys of the ring and checks
      the signatures it carries; the result is the literal data. A bad signature does
      not raise: AInfo tells. Raises when the message is not for a key of the ring. }
    function DecryptData(const AData: TBytes; out AInfo: TRALPGPInfo): TBytes;
    { Encrypts the message as multipart/encrypted for the certificates of its To, Cc and
      Bcc addresses (found by e-mail in the ring). }
    procedure Encrypt(AMessage: TRALMailMessage; AOut: TStream); overload;
    /// Same for the given certificates.
    procedure Encrypt(AMessage: TRALMailMessage; const ARecipients: array of TRALPGPCert;
      AOut: TStream); overload;
    { Encrypts a message to the encryption keys of the certificates (and to the sender's
      with EncryptToSelf), signed by the signer when ASign. The result is an armored
      message, or binary packets when AArmor is False. }
    function EncryptData(const AData: TBytes; const ARecipients: array of TRALPGPCert;
      ASign: Boolean = False; AArmor: Boolean = True): TBytes;
    { Encrypts a message already written as text (RFC 5322 headers, empty line, body):
      the content headers and the body are encrypted, the other headers stay open. }
    procedure EncryptStream(AIn: TStream; const ARecipients: array of TRALPGPCert;
      AOut: TStream);
    { Reads a PGP/MIME message from AIn: an encrypted one is decrypted with the keys of
      the ring, a signed one is verified, in any order and nesting. AMessage receives
      the content and AInfo what was found; a bad signature does not raise: AInfo
      tells. }
    procedure Open(AIn: TStream; AMessage: TRALMailMessage; out AInfo: TRALPGPInfo);
    { Same as Open, but the content goes to AOut as message text, with the original
      headers around it. }
    procedure OpenStream(AIn, AOut: TStream; out AInfo: TRALPGPInfo);
    { Signs the message: multipart/signed with a detached application/pgp-signature
      (SHA-256). The result is the whole message to send. }
    procedure Sign(AMessage: TRALMailMessage; AOut: TStream);
    /// Signs and then encrypts for the certificates of the message's addresses.
    procedure SignAndEncrypt(AMessage: TRALMailMessage; AOut: TStream); overload;
    /// Same for the given certificates.
    procedure SignAndEncrypt(AMessage: TRALMailMessage; const ARecipients: array of TRALPGPCert;
      AOut: TStream); overload;
    { Signs the data with the signer's key (SHA-256): a detached signature, or a signed
      message that carries the data. Armored unless AArmor is False. }
    function SignData(const AData: TBytes; ADetached: Boolean = True;
      AArmor: Boolean = True): TBytes;
    { Signs a message already written as text; the result can go to
      TRALSMTPClient.SendRaw. }
    procedure SignStream(AIn, AOut: TStream);
    { Checks a cleartext signed message (the text between the BEGIN PGP SIGNED MESSAGE and
      the signature); AContent receives the text. }
    procedure VerifyClearSigned(const AText: StringRAL; out AContent: StringRAL;
      out AInfo: TRALPGPInfo);
    { Checks a detached signature (armored or binary) over the data; a bad signature
      does not raise: AInfo tells. }
    procedure VerifyDetached(const AData, ASignature: TBytes; out AInfo: TRALPGPInfo);

    /// The certificates the component knows; Keys and KeyFile are loaded into it first.
    property KeyRing: TRALPGPKeyRing read GetRing;
    { A new certificate of KeyKind and KeyVersion for AUserID, kept in the ring and
      protected by Passphrase when it is not empty. A kind the version cannot carry
      (Ed448, SLH-DSA, or a post-quantum signing key with version 4; RSA with version 6)
      raises ERALOpenPGP. }
    function GenerateKey(const AUserID: StringRAL): TRALPGPCert;
  published
    { The AEAD mode of the version 2 encrypted data and of a version 6 password packet
      (OCB by default). }
    property AEAD: TRALPGPAEADMode read FAEAD write FAEAD default pgaOCB;
    /// The content encryption of Encrypt.
    property Cipher: TRALPGPCipher read FCipher write FCipher default pgcAES256;
    { Whether the signer's certificate is among the recipients, so the sender can open
      the copy it keeps. }
    property EncryptToSelf: Boolean read FEncryptToSelf write FEncryptToSelf default False;
    { A file with armored or binary keys (public and secret), loaded when needed in
      addition to Keys. }
    property KeyFile: string read FKeyFile write SetKeyFile;
    { The kind of key GenerateKey makes (Ed25519 by default). }
    property KeyKind: TRALPGPKeyKind read FKeyKind write FKeyKind default pkkEd25519;
    { The version of the keys GenerateKey makes: version 4 by default (what GnuPG 2.4
      reads), or version 6 (RFC 9580, required by Ed448 and the post-quantum signatures). }
    property KeyVersion: TRALPGPKeyVersion read FKeyVersion write FKeyVersion default pkv4;
    { Armored public and private key blocks; the private ones are the identity that
      signs and decrypts. }
    property Keys: TStrings read FKeys write SetKeys;
    { Which encrypted data packet Encrypt writes: version 1 (CFB with a SHA-1 MDC), version
      2 (AEAD, RFC 9580) or, by default, version 2 only when every recipient key is a
      version 6 key. }
    property EncryptFormat: TRALPGPFormat read FFormat write FFormat default pgfAuto;
    { Most bytes the compressed packet of a message may inflate to (a message
      holds one; one inside another is refused): past it the reading raises
      ERALOpenPGP (ecPGPDecompressLimit) before holding the rest. Default
      RALPGPDefaultMaxDecompressedSize (256 MB); 0 leaves only the process-wide
      RALMaxDecompressedSize, which holds either way. }
    property MaxDecompressedSize: IntegerRAL read FMaxDecompressedSize
      write FMaxDecompressedSize default RALPGPDefaultMaxDecompressedSize;
    { A password that also encrypts the messages Encrypt writes (a symmetric key packet next
      to the recipients' ones; alone when there are no recipients) and opens the messages
      that carry one. It stays in memory as text. }
    property Password: StringRAL read FPassword write FPassword;
    { The passphrase that unlocks protected secret keys. It stays in memory as text: leave
      it empty and unlock the certificates in code when that matters. }
    property Passphrase: StringRAL read FPassphrase write SetPassphrase;
    { Selects the signing certificate: a fingerprint, a key ID or part of a user ID;
      empty means the first certificate with a secret key. }
    property SignerKey: StringRAL read FSignerKey write SetSignerKey;
  end;

/// The CRC-24 checksum of ASCII armor (RFC 4880 6.1).
function RALPGPCRC24(const AData: TBytes): Cardinal;
{ Wraps bytes in an ASCII armor block of a type ('MESSAGE', 'PUBLIC KEY BLOCK',
  'PRIVATE KEY BLOCK', 'SIGNATURE') with the CRC-24 line. }
function RALPGPArmor(const AData: TBytes; const AType: StringRAL): StringRAL; overload;
{ The same, with the CRC-24 line only when AWithCRC: RFC 9580 6.1 says a writer of
  version 6 material leaves it out. }
function RALPGPArmor(const AData: TBytes; const AType: StringRAL; AWithCRC: Boolean): StringRAL; overload;
{ Reads the next armor block of the text from APos (from 1); APos moves past it. Returns
  False when there is none. The CRC-24, when present, is checked and raises when wrong. }
function RALPGPDearmor(const AText: StringRAL; var APos: IntegerRAL; out AType: StringRAL;
  out AData: TBytes): Boolean;
{ Splits binary data into packets: old and new header formats, and the partial lengths
  of new ones. }
function RALPGPReadPackets(const AData: TBytes): TRALPGPPackets;
/// A packet in the new header format with a definite length.
function RALPGPWritePacket(ATag: Byte; const ABody: TBytes): TBytes;

implementation

uses
  DateUtils, RALErrorCodes, RALMLKEM, RALMLDSA, RALSLHDSA, RALSHA3, RALPGPAEAD,
  RALHKDF;

const
  /// Carriage return.
  CCR = #13;
  /// Line feed.
  CLF = #10;
  /// Carriage return and line feed.
  CCRLF = #13#10;

  /// Packet tag: public-key encrypted session key.
  CTagPKESK = 1;
  /// Packet tag: signature.
  CTagSig = 2;
  /// Packet tag: symmetric-key encrypted session key.
  CTagSKESK = 3;
  /// Packet tag: one-pass signature.
  CTagOPS = 4;
  /// Packet tag: secret key.
  CTagSecKey = 5;
  /// Packet tag: public key.
  CTagPubKey = 6;
  /// Packet tag: secret subkey.
  CTagSecSub = 7;
  /// Packet tag: compressed data.
  CTagCompressed = 8;
  /// Packet tag: symmetrically encrypted data (no integrity check).
  CTagSED = 9;
  /// Packet tag: literal data.
  CTagLiteral = 11;
  /// Packet tag: user ID.
  CTagUserID = 13;
  /// Packet tag: public subkey.
  CTagPubSub = 14;
  /// Packet tag: padding.
  CTagPadding = 21;
  /// Packet tag: user attribute.
  CTagUAttr = 17;
  /// Packet tag: symmetrically encrypted and integrity protected data.
  CTagSEIPD = 18;

  /// Public key algorithm: RSA (encrypt or sign).
  CAlgRSA = 1;
  /// Public key algorithm: RSA encrypt only.
  CAlgRSAEnc = 2;
  /// Public key algorithm: RSA sign only.
  CAlgRSASign = 3;
  /// Public key algorithm: ECDH.
  CAlgECDH = 18;
  /// Public key algorithm: EdDSA.
  CAlgEdDSA = 22;
  /// Public key algorithm: native X25519 (RFC 9580), 32 octets, no MPI.
  CAlgX25519 = 25;
  /// Public key algorithm: native X448 (RFC 9580), 56 octets, no MPI.
  CAlgX448 = 26;
  /// Public key algorithm: native Ed25519 (RFC 9580), 32 octets, no MPI.
  CAlgEd25519 = 27;
  /// Public key algorithm: native Ed448 (RFC 9580), 57 octets, no MPI.
  CAlgEd448 = 28;
  /// Public key algorithm: ML-DSA-65 + Ed25519 (RFC 9980), version 6 keys only.
  CAlgMLDSA65Ed25519 = 30;
  /// Public key algorithm: ML-DSA-87 + Ed448 (RFC 9980), version 6 keys only.
  CAlgMLDSA87Ed448 = 31;
  /// Public key algorithm: SLH-DSA-SHAKE-128s (RFC 9980), version 6 keys only.
  CAlgSLHDSA128s = 32;
  /// Public key algorithm: SLH-DSA-SHAKE-128f (RFC 9980), version 6 keys only.
  CAlgSLHDSA128f = 33;
  /// Public key algorithm: SLH-DSA-SHAKE-256s (RFC 9980), version 6 keys only.
  CAlgSLHDSA256s = 34;
  /// Public key algorithm: ML-KEM-768 + X25519 (RFC 9980).
  CAlgMLKEM768X25519 = 35;
  /// Public key algorithm: ML-KEM-1024 + X448 (RFC 9980), version 6 keys only.
  CAlgMLKEM1024X448 = 36;
  /// The domain separator of the RFC 9980 key combiner.
  CCompositeDomSep = 'OpenPGPCompositeKDFv1';

  /// Symmetric algorithm: AES-128.
  CSymAES128 = 7;
  /// Symmetric algorithm: AES-192.
  CSymAES192 = 8;
  /// Symmetric algorithm: AES-256.
  CSymAES256 = 9;

  /// Hash algorithm: SHA-1.
  CHashSHA1 = 2;
  /// Hash algorithm: SHA-256.
  CHashSHA256 = 8;
  /// Hash algorithm: SHA-384.
  CHashSHA384 = 9;
  /// Hash algorithm: SHA-512.
  CHashSHA512 = 10;
  /// Hash algorithm: SHA-224.
  CHashSHA224 = 11;
  /// Hash algorithm: SHA3-256 (RFC 9580).
  CHashSHA3_256 = 12;
  /// Hash algorithm: SHA3-512 (RFC 9580).
  CHashSHA3_512 = 14;

  /// The OID of SHA-224.
  OID_SHA224_DER = '2.16.840.1.101.3.4.2.4';

  /// The curve OIDs as OpenPGP writes them (without the DER header).
  COIDEd25519: array[0..8] of Byte = ($2B, $06, $01, $04, $01, $DA, $47, $0F, $01);
  /// The OID of Curve25519 as ECDH keys write it.
  COIDCurve25519: array[0..9] of Byte = ($2B, $06, $01, $04, $01, $97, $55, $01, $05, $01);
  /// The fixed sender text of the ECDH key derivation (RFC 6637 8).
  CAnonymousSender = 'Anonymous Sender    ';
  /// The default initial value of the AES key wrap (RFC 3394).
  CKeyWrapIV: array[0..7] of Byte = ($A6, $A6, $A6, $A6, $A6, $A6, $A6, $A6);
  /// S2K count byte used when writing a protected key: (16 + 6) shl (9 + 6) octets.
  CS2KCountByte = $96;

type
  /// A parsed signature packet.
  TPGPSig = record
    /// Signature version.
    Version: Byte;
    /// Signature type.
    SigType: Byte;
    /// Public key algorithm.
    PkAlgo: Byte;
    /// Hash algorithm.
    HashAlgo: Byte;
    /// The hashed subpacket area.
    Hashed: TBytes;
    /// The unhashed subpacket area.
    Unhashed: TBytes;
    /// The left 16 bits of the digest.
    Left2: array[0..1] of Byte;
    /// The salt of a version 6 signature (empty for version 4).
    Salt: TBytes;
    /// The signature integers.
    Mpis: array of TBytes;
    /// Signature creation time as a Unix timestamp; 0 = absent.
    Created: Cardinal;
    /// The issuer key ID subpacket (8 bytes) or empty.
    IssuerID: TBytes;
    /// The issuer fingerprint subpacket (20 bytes for a v4 key, 32 for a v6 key) or empty.
    IssuerFP: TBytes;
    /// The key flags subpacket; -1 = absent.
    KeyFlags: IntegerRAL;
    /// The key expiration subpacket in seconds; -1 = absent.
    KeyExpire: Int64RAL;
    { The embedded signature subpacket (a signature packet body) or empty: the
      primary key binding signature a signing subkey's binding carries. }
    Embedded: TBytes;
  end;

  /// What processing a message found: the content and the signatures to check.
  TPGPState = record
    /// The literal data found.
    Literal: TBytes;
    /// Whether a literal data packet was found.
    HasLiteral: Boolean;
    /// The signatures found.
    Sigs: array of TPGPSig;
    /// Whether a layer was decrypted.
    Encrypted: Boolean;
    /// The content cipher name.
    Cipher: StringRAL;
    /// Whether a compressed packet was met: a message holds at most one.
    Inflated: Boolean;
  end;

  { The output of Inflate: memory that refuses to grow past a limit. A TStream
    over a TMemoryStream, not a TMemoryStream: on 64-bit Delphi a
    TMemoryStream takes WriteBuffer through its NativeInt Write, which an
    override of the Longint one never sees; TStream's NativeInt Write calls
    the Longint one. }
  TRALPGPInflateStream = class(TStream)
  private
    /// The bytes written.
    FData: TMemoryStream;
    /// Most bytes it takes; 0 = no limit.
    FLimit: Int64;
  protected
    function GetSize: Int64; override;
  public
    /// A stream of at most ALimit bytes (0 = no limit).
    constructor Create(ALimit: Int64);
    destructor Destroy; override;

    function Read(var Buffer; Count: Longint): Longint; override;
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
    /// Raises ecPGPDecompressLimit when the write would pass the limit.
    function Write(const Buffer; Count: Longint): Longint; override;

    /// The bytes written.
    property Data: TMemoryStream read FData;
  end;

  /// Where a message splits: the open headers, the content headers and the body.
  TMsgSplit = record
    /// The body after the empty line.
    Body: TBytes;
    /// The unfolded Content-Type value.
    ContentType: StringRAL;
    /// The Content-* header fields.
    Entity: TBytes;
    /// The other header fields.
    Outer: TBytes;
  end;

{ ---------------------------------------------------------------- errors }

/// Raises an invalid packet error.
procedure FailPacket(const AWhat: StringRAL);
begin
  raise ERALOpenPGP.Create(Format(emPGPBadPacket, [string(AWhat)]));
end;

/// Raises an invalid key error.
procedure FailKey(const AWhat: StringRAL);
begin
  raise ERALOpenPGP.Create(Format(emPGPBadKey, [string(AWhat)]));
end;

/// Raises an invalid armor error.
procedure FailArmor(const AWhat: StringRAL);
begin
  raise ERALOpenPGP.Create(Format(emPGPBadArmor, [string(AWhat)]));
end;

/// Raises a not supported error.
procedure FailUnsupported(const AWhat: StringRAL);
begin
  raise ERALOpenPGP.Create(Format(emPGPUnsupported, [string(AWhat)]));
end;

{ ---------------------------------------------------------------- bytes }

/// The bytes of A followed by the bytes of B.
function Cat(const A, B: TBytes): TBytes;
begin
  Result := nil;
  SetLength(Result, Length(A) + Length(B));
  if Length(A) > 0 then
    Move(A[0], Result[0], Length(A));
  if Length(B) > 0 then
    Move(B[0], Result[Length(A)], Length(B));
end;

/// A zero-based slice of ALength bytes from AStart.
function Slice(const A: TBytes; AStart, ALength: IntegerRAL): TBytes;
begin
  Result := nil;
  if ALength < 0 then
    ALength := 0;
  SetLength(Result, ALength);
  if ALength > 0 then
    Move(A[AStart], Result[0], ALength);
end;

/// Whether ASize is the size of an AES key: 16, 24 or 32 bytes.
function IsAESKeySize(ASize: IntegerRAL): Boolean;
begin
  Result := (ASize = 16) or (ASize = 24) or (ASize = 32);
end;

/// Whether ASize is the size of a fingerprint: 20 bytes (version 4) or 32 (version 6).
function IsFingerprintSize(ASize: IntegerRAL): Boolean;
begin
  Result := (ASize = 20) or (ASize = 32);
end;

/// Whether the two byte arrays hold the same bytes (constant time for equal lengths).
function SameBytes(const A, B: TBytes): Boolean;
var
  vInt: IntegerRAL;
  vDiff: Byte;
begin
  Result := Length(A) = Length(B);
  if not Result then
    Exit;
  vDiff := 0;
  for vInt := 0 to High(A) do
    vDiff := vDiff or (A[vInt] xor B[vInt]);
  Result := vDiff = 0;
end;

/// The bytes of a text as they are.
function StrBytes(const AText: StringRAL): TBytes;
begin
  Result := RALStringToBytes(AText);
end;

/// Appends AText to a stream.
procedure PutStr(AStream: TStream; const AText: StringRAL);
begin
  if AText <> '' then
    AStream.WriteBuffer(Pointer(AText)^, Length(AText));
end;

/// Appends bytes to a stream.
procedure PutBytes(AStream: TStream; const AData: TBytes);
begin
  if Length(AData) > 0 then
    AStream.WriteBuffer(AData[0], Length(AData));
end;

/// The whole content of a stream from its position.
function ReadAll(AStream: TStream): TBytes;
var
  vLen: Int64RAL;
begin
  Result := nil;
  vLen := AStream.Size - AStream.Position;
  SetLength(Result, vLen);
  if vLen > 0 then
    AStream.ReadBuffer(Result[0], vLen);
end;

/// The bytes written to a memory stream.
function StreamBytes(AStream: TMemoryStream): TBytes;
begin
  Result := nil;
  SetLength(Result, AStream.Size);
  if AStream.Size > 0 then
    Move(AStream.Memory^, Result[0], AStream.Size);
end;

/// The text written to a memory stream.
function StreamText(AStream: TMemoryStream): StringRAL;
begin
  Result := '';
  SetLength(Result, AStream.Size);
  if AStream.Size > 0 then
    Move(AStream.Memory^, Pointer(Result)^, AStream.Size);
end;

/// ASCII lower case of a text, byte by byte.
function LowerAscii(const AText: StringRAL): StringRAL;
var
  vInt: IntegerRAL;
begin
  Result := '';
  SetLength(Result, Length(AText));
  for vInt := 1 to Length(AText) do
    if (AText[vInt] >= 'A') and (AText[vInt] <= 'Z') then
      Result[vInt] := AnsiChar(Ord(AText[vInt]) + 32)
    else
      Result[vInt] := AText[vInt];
end;

/// The position from 1 where ASub starts in AText at or after AFrom; 0 when absent.
function FindText(const ASub, AText: StringRAL; AFrom: IntegerRAL): IntegerRAL;
var
  vInt, vJ, vLast: IntegerRAL;
begin
  Result := 0;
  if (ASub = '') or (AFrom < 1) then
    Exit;
  vLast := Length(AText) - Length(ASub) + 1;
  vInt := AFrom;
  while vInt <= vLast do
  begin
    if AText[vInt] = ASub[1] then
    begin
      vJ := 2;
      while (vJ <= Length(ASub)) and (AText[vInt + vJ - 1] = ASub[vJ]) do
        Inc(vJ);
      if vJ > Length(ASub) then
      begin
        Result := vInt;
        Exit;
      end;
    end;
    Inc(vInt);
  end;
end;

/// A big-endian 16-bit value.
function BE16(AValue: Cardinal): TBytes;
begin
  Result := nil;
  SetLength(Result, 2);
  Result[0] := (AValue shr 8) and $FF;
  Result[1] := AValue and $FF;
end;

/// A big-endian 32-bit value.
function BE32(AValue: Cardinal): TBytes;
begin
  Result := nil;
  SetLength(Result, 4);
  Result[0] := (AValue shr 24) and $FF;
  Result[1] := (AValue shr 16) and $FF;
  Result[2] := (AValue shr 8) and $FF;
  Result[3] := AValue and $FF;
end;

/// Reads a big-endian 16-bit value; raises when the data is short.
function RdBE16(const A: TBytes; APos: IntegerRAL): Cardinal;
begin
  if (APos < 0) or (APos + 2 > Length(A)) then
    FailPacket('truncated');
  Result := (Cardinal(A[APos]) shl 8) or A[APos + 1];
end;

/// Reads a big-endian 32-bit value; raises when the data is short.
function RdBE32(const A: TBytes; APos: IntegerRAL): Cardinal;
begin
  if (APos < 0) or (APos + 4 > Length(A)) then
    FailPacket('truncated');
  Result := (Cardinal(A[APos]) shl 24) or (Cardinal(A[APos + 1]) shl 16) or
    (Cardinal(A[APos + 2]) shl 8) or A[APos + 3];
end;

/// One byte as a byte array.
function OneByte(AValue: Byte): TBytes;
begin
  Result := nil;
  SetLength(Result, 1);
  Result[0] := AValue;
end;

/// A constant array as bytes.
function ConstBytes(const AData: array of Byte): TBytes;
begin
  Result := nil;
  SetLength(Result, Length(AData));
  if Length(AData) > 0 then
    Move(AData[0], Result[0], Length(AData));
end;

/// The bytes in reverse order.
function Reverse(const A: TBytes): TBytes;
var
  vInt: IntegerRAL;
begin
  Result := nil;
  SetLength(Result, Length(A));
  for vInt := 0 to High(A) do
    Result[High(A) - vInt] := A[vInt];
end;

/// The value as exactly ALength bytes: zeros in front, or leading zeros cut.
function PadLeft(const A: TBytes; ALength: IntegerRAL): TBytes;
var
  vSkip: IntegerRAL;
begin
  Result := nil;
  vSkip := 0;
  while (Length(A) - vSkip > ALength) and (A[vSkip] = 0) do
    Inc(vSkip);
  if Length(A) - vSkip > ALength then
    FailPacket('value too long');
  SetLength(Result, ALength);
  if ALength > 0 then
    FillChar(Result[0], ALength, 0);
  if Length(A) - vSkip > 0 then
    Move(A[vSkip], Result[ALength - (Length(A) - vSkip)], Length(A) - vSkip);
end;

/// Upper case hexadecimal of the bytes.
function HexOf(const A: TBytes): StringRAL;
const
  CDigits: array[0..15] of AnsiChar = '0123456789ABCDEF';
var
  vInt: IntegerRAL;
begin
  Result := '';
  SetLength(Result, Length(A) * 2);
  for vInt := 0 to High(A) do
  begin
    Result[vInt * 2 + 1] := CDigits[A[vInt] shr 4];
    Result[vInt * 2 + 2] := CDigits[A[vInt] and 15];
  end;
end;

/// Bytes of a hexadecimal text; False when it is not hexadecimal.
function ParseHex(const AText: StringRAL; out ABytes: TBytes): Boolean;
var
  vInt: IntegerRAL;

  function Nibble(AChar: AnsiChar): IntegerRAL;
  begin
    case AChar of
      '0'..'9': Result := Ord(AChar) - Ord('0');
      'a'..'f': Result := Ord(AChar) - Ord('a') + 10;
      'A'..'F': Result := Ord(AChar) - Ord('A') + 10;
    else
      Result := -1;
    end;
  end;

begin
  Result := (Length(AText) > 0) and (Length(AText) mod 2 = 0);
  SetLength(ABytes, Length(AText) div 2);
  if not Result then
    Exit;
  for vInt := 0 to High(ABytes) do
  begin
    if (Nibble(AText[vInt * 2 + 1]) < 0) or (Nibble(AText[vInt * 2 + 2]) < 0) then
    begin
      Result := False;
      Exit;
    end;
    ABytes[vInt] := (Nibble(AText[vInt * 2 + 1]) shl 4) or Nibble(AText[vInt * 2 + 2]);
  end;
end;

/// The seconds from 1970 (UTC) to a date.
function ToUnix(ADate: TDateTime): Cardinal;
begin
  Result := Cardinal(Trunc((ADate - 25569) * 86400));
end;

/// The date (UTC) a number of seconds after 1970.
function FromUnix(ASeconds: Cardinal): TDateTime;
begin
  Result := 25569 + ASeconds / 86400;
end;

/// The seconds from 1970 to now (UTC).
function UnixNow: Cardinal;
begin
  Result := ToUnix(RALNowUTC);
end;

{ ---------------------------------------------------------------- MPI }

/// The multiprecision integer of a big-endian value: bit count, then the bytes.
function MPIWrite(const AValue: TBytes): TBytes;
var
  vSkip, vBits: IntegerRAL;
  vTop: Byte;
begin
  vSkip := 0;
  while (vSkip < Length(AValue)) and (AValue[vSkip] = 0) do
    Inc(vSkip);
  if vSkip = Length(AValue) then
  begin
    Result := BE16(0);
    Exit;
  end;
  vTop := AValue[vSkip];
  vBits := (Length(AValue) - vSkip) * 8;
  while (vTop and $80) = 0 do
  begin
    vTop := (vTop shl 1) and $FF;
    Dec(vBits);
  end;
  Result := Cat(BE16(vBits), Slice(AValue, vSkip, Length(AValue) - vSkip));
end;

/// Reads a multiprecision integer; its bytes without the bit count.
function MPIRead(const A: TBytes; var APos: IntegerRAL): TBytes;
var
  vBits, vLen: IntegerRAL;
begin
  vBits := RdBE16(A, APos);
  vLen := (vBits + 7) div 8;
  Inc(APos, 2);
  if vLen > Length(A) - APos then
    FailPacket('truncated integer');
  Result := Slice(A, APos, vLen);
  Inc(APos, vLen);
end;

{ ---------------------------------------------------------------- CRC-24 and armor }

function RALPGPCRC24(const AData: TBytes): Cardinal;
var
  vInt, vJ: IntegerRAL;
  vCrc: Cardinal;
begin
  vCrc := $B704CE;
  for vInt := 0 to High(AData) do
  begin
    vCrc := vCrc xor (Cardinal(AData[vInt]) shl 16);
    for vJ := 0 to 7 do
    begin
      vCrc := (vCrc shl 1) and $1FFFFFF;
      if (vCrc and $1000000) <> 0 then
        vCrc := vCrc xor $1864CFB;
    end;
  end;
  Result := vCrc and $FFFFFF;
end;

function RALPGPArmor(const AData: TBytes; const AType: StringRAL): StringRAL;
begin
  Result := RALPGPArmor(AData, AType, True);
end;

function RALPGPArmor(const AData: TBytes; const AType: StringRAL; AWithCRC: Boolean): StringRAL;
var
  vText: StringRAL;
  vOut: TMemoryStream;
  vPos: IntegerRAL;
  vCRC: Cardinal;
  vCrcBytes: TBytes;
begin
  vText := TRALBase64.Encode(AData);
  vCRC := RALPGPCRC24(AData);
  SetLength(vCrcBytes, 3);
  vCrcBytes[0] := (vCRC shr 16) and $FF;
  vCrcBytes[1] := (vCRC shr 8) and $FF;
  vCrcBytes[2] := vCRC and $FF;
  vOut := TMemoryStream.Create;
  try
    PutStr(vOut, '-----BEGIN PGP ' + AType + '-----' + CLF + CLF);
    vPos := 1;
    while vPos <= Length(vText) do
    begin
      PutStr(vOut, Copy(vText, vPos, 64) + CLF);
      Inc(vPos, 64);
    end;
    if AWithCRC then
      PutStr(vOut, '=' + TRALBase64.Encode(vCrcBytes) + CLF);
    PutStr(vOut, '-----END PGP ' + AType + '-----' + CLF);
    Result := StreamText(vOut);
  finally
    vOut.Free;
  end;
end;

function RALPGPDearmor(const AText: StringRAL; var APos: IntegerRAL; out AType: StringRAL;
  out AData: TBytes): Boolean;
var
  vStart, vEnd, vLineEnd, vNext: IntegerRAL;
  vLine, vBody: StringRAL;
  vInHeader, vDone: Boolean;
  vHaveCRC: Boolean;
  vCRC: Cardinal;
  vCrcBytes: TBytes;
  vBody64: TMemoryStream;
  vText: StringRAL;
begin
  Result := False;
  SetLength(AData, 0);
  AType := '';
  vStart := FindText('-----BEGIN PGP ', AText, APos);
  while (vStart > 1) and not (AText[vStart - 1] in [#10, #13]) do
    vStart := FindText('-----BEGIN PGP ', AText, vStart + 1);
  if vStart = 0 then
    Exit;
  vEnd := FindText('-----', AText, vStart + 15);
  if vEnd = 0 then
    Exit;
  AType := Copy(AText, vStart + 15, vEnd - vStart - 15);
  vLineEnd := vEnd + 5;
  while (vLineEnd <= Length(AText)) and (AText[vLineEnd] <> CLF) do
    Inc(vLineEnd);
  vNext := vLineEnd + 1;
  vInHeader := True;
  vDone := False;
  vHaveCRC := False;
  vCRC := 0;
  vBody64 := TMemoryStream.Create;
  try
    while (vNext <= Length(AText)) and not vDone do
    begin
      vLineEnd := vNext;
      while (vLineEnd <= Length(AText)) and (AText[vLineEnd] <> CLF) do
        Inc(vLineEnd);
      vLine := Copy(AText, vNext, vLineEnd - vNext);
      vNext := vLineEnd + 1;
      while (vLine <> '') and (vLine[Length(vLine)] in [CCR, ' ', #9]) do
        Delete(vLine, Length(vLine), 1);
      if vInHeader then
      begin
        if vLine = '' then
          vInHeader := False;
      end
      else if Copy(vLine, 1, 5) = '-----' then
      begin
        vDone := True;
        APos := vNext;
      end
      else if (vLine <> '') and (vLine[1] = '=') and not vHaveCRC then
      begin
        vHaveCRC := True;
        vCrcBytes := TRALBase64.DecodeAsBytes(Copy(vLine, 2, Length(vLine)));
        if Length(vCrcBytes) <> 3 then
          FailArmor('checksum');
        vCRC := (Cardinal(vCrcBytes[0]) shl 16) or (Cardinal(vCrcBytes[1]) shl 8) or vCrcBytes[2];
      end
      else
        PutStr(vBody64, vLine);
    end;
    if not vDone then
      FailArmor('no end line');
    vBody := StreamText(vBody64);
  finally
    vBody64.Free;
  end;
  vText := vBody;
  if vText = '' then
    SetLength(AData, 0)
  else
    AData := TRALBase64.DecodeAsBytes(vText);
  if vHaveCRC and (RALPGPCRC24(AData) <> vCRC) then
    FailArmor('checksum');
  Result := True;
end;

{ ---------------------------------------------------------------- packets }

function RALPGPReadPackets(const AData: TBytes): TRALPGPPackets;
var
  vPos, vCount, vLen, vFirst, vSecond: IntegerRAL;
  vHead, vTag: Byte;
  vBody: TBytes;
  vPartial: Boolean;

  procedure Append(ALength: IntegerRAL);
  begin
    // compared without a sum: vPos + a length near 2^31 wraps below zero
    if (ALength < 0) or (ALength > Length(AData) - vPos) then
      FailPacket('truncated');
    if ALength > 0 then
    begin
      SetLength(vBody, Length(vBody) + ALength);
      Move(AData[vPos], vBody[Length(vBody) - ALength], ALength);
    end;
    Inc(vPos, ALength);
  end;

begin
  Result := nil;
  SetLength(Result, 0);
  vPos := 0;
  vCount := 0;
  while vPos < Length(AData) do
  begin
    vHead := AData[vPos];
    Inc(vPos);
    if (vHead and $80) = 0 then
      FailPacket('bad header');
    SetLength(vBody, 0);
    if (vHead and $40) <> 0 then
    begin
      vTag := vHead and $3F;
      repeat
        vPartial := False;
        if vPos >= Length(AData) then
          FailPacket('truncated');
        vFirst := AData[vPos];
        Inc(vPos);
        if vFirst < 192 then
          vLen := vFirst
        else if vFirst < 224 then
        begin
          if vPos >= Length(AData) then
            FailPacket('truncated');
          vSecond := AData[vPos];
          Inc(vPos);
          vLen := ((vFirst - 192) shl 8) + vSecond + 192;
        end
        else if vFirst < 255 then
        begin
          vLen := 1 shl (vFirst and 31);
          vPartial := True;
        end
        else
        begin
          vLen := Integer(RdBE32(AData, vPos));
          Inc(vPos, 4);
        end;
        Append(vLen);
      until not vPartial;
    end
    else
    begin
      vTag := (vHead shr 2) and $0F;
      case vHead and 3 of
        0:
          begin
            if vPos >= Length(AData) then
              FailPacket('truncated');
            vLen := AData[vPos];
            Inc(vPos);
          end;
        1:
          begin
            vLen := Integer(RdBE16(AData, vPos));
            Inc(vPos, 2);
          end;
        2:
          begin
            vLen := Integer(RdBE32(AData, vPos));
            Inc(vPos, 4);
          end;
      else
        vLen := Length(AData) - vPos;
      end;
      Append(vLen);
    end;
    SetLength(Result, vCount + 1);
    Result[vCount].Tag := vTag;
    Result[vCount].Body := vBody;
    Inc(vCount);
  end;
end;

function RALPGPWritePacket(ATag: Byte; const ABody: TBytes): TBytes;
var
  vHead: TBytes;
  vLen: IntegerRAL;
begin
  vLen := Length(ABody);
  if vLen < 192 then
  begin
    SetLength(vHead, 2);
    vHead[1] := vLen;
  end
  else if vLen < 8384 then
  begin
    SetLength(vHead, 3);
    vHead[1] := ((vLen - 192) shr 8) + 192;
    vHead[2] := (vLen - 192) and $FF;
  end
  else
    vHead := Cat(OneByte(0), Cat(OneByte(255), BE32(vLen)));
  vHead[0] := $C0 or (ATag and $3F);
  Result := Cat(vHead, ABody);
end;

{ ---------------------------------------------------------------- hashes and AES }

/// A hash object for an OpenPGP hash algorithm id.
function NewHash(AAlg: Byte): TRALHashBase;
begin
  case AAlg of
    CHashSHA1:
      Result := TRALSHA1.Create;
    CHashSHA256:
      Result := TRALSHA2_32.Create;
    CHashSHA224:
      begin
        Result := TRALSHA2_32.Create;
        TRALSHA2_32(Result).Version := rsv224;
      end;
    CHashSHA384:
      begin
        Result := TRALSHA2_64.Create;
        TRALSHA2_64(Result).Version := rsv384;
      end;
    CHashSHA512:
      Result := TRALSHA2_64.Create;
    CHashSHA3_256:
      begin
        Result := TRALSHA3.Create;
        TRALSHA3(Result).Version := rs3_256;
      end;
    CHashSHA3_512:
      begin
        Result := TRALSHA3.Create;
        TRALSHA3(Result).Version := rs3_512;
      end;
  else
    Result := nil;
    FailUnsupported('hash algorithm ' + StringRAL(IntToStr(AAlg)));
  end;
end;

/// The digest of AData with an OpenPGP hash algorithm.
function HashBytes(AAlg: Byte; const AData: TBytes): TBytes;
var
  vHash: TRALHashBase;
begin
  vHash := NewHash(AAlg);
  try
    vHash.HashBegin;
    if Length(AData) > 0 then
      vHash.HashUpdate(@AData[0], Length(AData));
    Result := vHash.HashEnd;
  finally
    vHash.Free;
  end;
end;

/// The name of an OpenPGP hash algorithm as micalg and info show it.
function HashName(AAlg: Byte): StringRAL;
begin
  case AAlg of
    CHashSHA1: Result := 'SHA1';
    CHashSHA256: Result := 'SHA256';
    CHashSHA224: Result := 'SHA224';
    CHashSHA384: Result := 'SHA384';
    CHashSHA512: Result := 'SHA512';
    CHashSHA3_256: Result := 'SHA3-256';
    CHashSHA3_512: Result := 'SHA3-512';
  else
    Result := 'hash' + StringRAL(IntToStr(AAlg));
  end;
end;

/// The OID of the hash of a DigestInfo.
function HashOID(AAlg: Byte): StringRAL;
begin
  case AAlg of
    CHashSHA1: Result := OID_SHA1;
    CHashSHA256: Result := OID_SHA256;
    CHashSHA224: Result := OID_SHA224_DER;
    CHashSHA384: Result := OID_SHA384;
    CHashSHA512: Result := OID_SHA512;
  else
    Result := '';
  end;
end;

/// The key size of an OpenPGP symmetric algorithm; 0 when it is not an AES.
function SymKeySize(AAlg: Byte): IntegerRAL;
begin
  case AAlg of
    CSymAES128: Result := 16;
    CSymAES192: Result := 24;
    CSymAES256: Result := 32;
  else
    Result := 0;
  end;
end;

/// The name of a symmetric algorithm.
function SymName(AAlg: Byte): StringRAL;
begin
  case AAlg of
    CSymAES128: Result := 'aes128';
    CSymAES192: Result := 'aes192';
    CSymAES256: Result := 'aes256';
  else
    Result := 'cipher' + StringRAL(IntToStr(AAlg));
  end;
end;

/// Sixteen zero bytes.
function ZeroIV: TBytes;
begin
  Result := nil;
  SetLength(Result, 16);
  FillChar(Result[0], 16, 0);
end;

/// Encrypts one 16-byte block with AES (ECB) as the first block of a zero-IV CBC.
function AESEncBlock(const AKey, ABlock: TBytes): TBytes;
var
  vOut: TBytes;
begin
  vOut := RALAESCBCEncrypt(AKey, ZeroIV, ABlock);
  Result := Slice(vOut, 0, 16);
end;

/// Decrypts one 16-byte block with AES (ECB) through a CBC block followed by padding.
function AESDecBlock(const AKey, ABlock: TBytes): TBytes;
var
  vPad, vJoined: TBytes;
begin
  SetLength(vPad, 0);
  vPad := RALAESCBCEncrypt(AKey, ABlock, vPad);
  vJoined := Cat(ABlock, Slice(vPad, 0, 16));
  if not RALAESCBCDecrypt(AKey, ZeroIV, vJoined, Result) or (Length(Result) <> 16) then
    raise ERALOpenPGP.Create(emPGPDecryptFailed);
end;

/// AES in CFB mode (128-bit feedback, as OpenPGP uses it) over AData in place.
procedure CFBCrypt(const AKey, AIV: TBytes; var AData: TBytes; AEncrypt: Boolean);
var
  vFR, vKS: TBytes;
  vCt: array[0..15] of Byte;
  vPos, vN, vInt: IntegerRAL;
begin
  vFR := Slice(AIV, 0, 16);
  vPos := 0;
  while vPos < Length(AData) do
  begin
    vKS := AESEncBlock(AKey, vFR);
    vN := Length(AData) - vPos;
    if vN > 16 then
      vN := 16;
    if AEncrypt then
    begin
      for vInt := 0 to vN - 1 do
        AData[vPos + vInt] := AData[vPos + vInt] xor vKS[vInt];
      Move(AData[vPos], vFR[0], vN);
    end
    else
    begin
      Move(AData[vPos], vCt[0], vN);
      for vInt := 0 to vN - 1 do
        AData[vPos + vInt] := AData[vPos + vInt] xor vKS[vInt];
      Move(vCt[0], vFR[0], vN);
    end;
    Inc(vPos, vN);
  end;
end;

/// AES key wrap (RFC 3394) of 8n bytes.
function AESKeyWrap(const AKEK, APlain: TBytes): TBytes;
var
  vA, vR, vB: TBytes;
  vN, vI, vJ: IntegerRAL;
  vT: Cardinal;
begin
  vN := Length(APlain) div 8;
  vA := ConstBytes(CKeyWrapIV);
  vR := Slice(APlain, 0, Length(APlain));
  for vJ := 0 to 5 do
    for vI := 1 to vN do
    begin
      vB := AESEncBlock(AKEK, Cat(vA, Slice(vR, (vI - 1) * 8, 8)));
      vT := Cardinal(vN * vJ + vI);
      vA := Slice(vB, 0, 8);
      vA[4] := vA[4] xor ((vT shr 24) and $FF);
      vA[5] := vA[5] xor ((vT shr 16) and $FF);
      vA[6] := vA[6] xor ((vT shr 8) and $FF);
      vA[7] := vA[7] xor (vT and $FF);
      Move(vB[8], vR[(vI - 1) * 8], 8);
    end;
  Result := Cat(vA, vR);
end;

/// AES key unwrap; False when the integrity check fails.
function AESKeyUnwrap(const AKEK, AWrapped: TBytes; out APlain: TBytes): Boolean;
var
  vA, vR, vB: TBytes;
  vN, vI, vJ: IntegerRAL;
  vT: Cardinal;
begin
  Result := False;
  SetLength(APlain, 0);
  if (Length(AWrapped) < 24) or (Length(AWrapped) mod 8 <> 0) then
    Exit;
  vN := Length(AWrapped) div 8 - 1;
  vA := Slice(AWrapped, 0, 8);
  vR := Slice(AWrapped, 8, vN * 8);
  for vJ := 5 downto 0 do
    for vI := vN downto 1 do
    begin
      vT := Cardinal(vN * vJ + vI);
      vA[4] := vA[4] xor ((vT shr 24) and $FF);
      vA[5] := vA[5] xor ((vT shr 16) and $FF);
      vA[6] := vA[6] xor ((vT shr 8) and $FF);
      vA[7] := vA[7] xor (vT and $FF);
      vB := AESDecBlock(AKEK, Cat(vA, Slice(vR, (vI - 1) * 8, 8)));
      vA := Slice(vB, 0, 8);
      Move(vB[8], vR[(vI - 1) * 8], 8);
    end;
  if SameBytes(vA, ConstBytes(CKeyWrapIV)) then
  begin
    APlain := vR;
    Result := True;
  end;
end;

/// The iterated and salted (or simple) string-to-key of RFC 4880 3.7.
function S2KDerive(AHashAlg, AMode: Byte; const ASalt: TBytes; ACountByte: Byte;
  const APass: TBytes; AKeyLen: IntegerRAL): TBytes;
var
  vSets, vK: IntegerRAL;
  vHash: TRALHashBase;
  vSrc: TBytes;
  vTotal: Int64RAL;
  vZero: Byte;
begin
  Result := nil;
  SetLength(Result, 0);
  vZero := 0;
  vSets := 0;
  if AMode = 0 then
    vSrc := APass
  else
    vSrc := Cat(ASalt, APass);
  while Length(Result) < AKeyLen do
  begin
    vHash := NewHash(AHashAlg);
    try
      vHash.HashBegin;
      for vK := 1 to vSets do
        vHash.HashUpdate(@vZero, 1);
      if AMode = 3 then
      begin
        vTotal := Int64RAL(16 + (ACountByte and 15)) shl ((ACountByte shr 4) + 6);
        if vTotal < Length(vSrc) then
          vTotal := Length(vSrc);
        while vTotal >= Length(vSrc) do
        begin
          if Length(vSrc) = 0 then
            Break;
          vHash.HashUpdate(@vSrc[0], Length(vSrc));
          Dec(vTotal, Length(vSrc));
        end;
        if (vTotal > 0) and (Length(vSrc) > 0) then
          vHash.HashUpdate(@vSrc[0], vTotal);
      end
      else if Length(vSrc) > 0 then
        vHash.HashUpdate(@vSrc[0], Length(vSrc));
      Result := Cat(Result, vHash.HashEnd);
    finally
      vHash.Free;
    end;
    Inc(vSets);
  end;
  SetLength(Result, AKeyLen);
end;

/// The Key ID of a fingerprint: the last 8 octets of a v4 one, the first 8 of a v6 one.
function KeyIDOf(const AFingerprint: TBytes): TBytes;
begin
  if Length(AFingerprint) = 32 then
    Result := Slice(AFingerprint, 0, 8)
  else
    Result := Slice(AFingerprint, 12, 8);
end;

/// The salt size of a v6 signature for a hash algorithm (RFC 9580 table 23); 0 = unknown.
function SaltSizeOf(AHash: Byte): IntegerRAL;
begin
  case AHash of
    CHashSHA224, CHashSHA256, 12: Result := 16;
    CHashSHA384: Result := 24;
    CHashSHA512, 14: Result := 32;
  else
    Result := 0;
  end;
end;

/// The 16-bit sum of the bytes (secret key checksum and session key checksum).
function Checksum16(const A: TBytes): Cardinal;
var
  vInt: IntegerRAL;
begin
  Result := 0;
  for vInt := 0 to High(A) do
    Result := (Result + A[vInt]) and $FFFF;
end;

{ ---------------------------------------------------------------- signatures }

/// Reads the subpackets of one area into the signature record.
procedure ParseSubpackets(const A: TBytes; AHashed: Boolean; var S: TPGPSig);
var
  vPos, vLen, vType: IntegerRAL;
  vFirst: Byte;
  vData: TBytes;
begin
  vPos := 0;
  while vPos < Length(A) do
  begin
    vFirst := A[vPos];
    Inc(vPos);
    if vFirst < 192 then
      vLen := vFirst
    else if vFirst < 255 then
    begin
      if vPos >= Length(A) then
        FailPacket('subpacket');
      vLen := ((vFirst - 192) shl 8) + A[vPos] + 192;
      Inc(vPos);
    end
    else
    begin
      vLen := Integer(RdBE32(A, vPos));
      Inc(vPos, 4);
    end;
    if (vLen < 1) or (vLen > Length(A) - vPos) then
      FailPacket('subpacket');
    vType := A[vPos] and $7F;
    vData := Slice(A, vPos + 1, vLen - 1);
    Inc(vPos, vLen);
    case vType of
      2:
        if AHashed and (Length(vData) = 4) then
          S.Created := RdBE32(vData, 0);
      9:
        if AHashed and (Length(vData) = 4) then
          S.KeyExpire := RdBE32(vData, 0);
      16:
        if Length(vData) = 8 then
          S.IssuerID := vData;
      27:
        if AHashed and (Length(vData) >= 1) then
          S.KeyFlags := vData[0];
      32:
        S.Embedded := vData;
      33:
        if (Length(vData) = 21) and (vData[0] = 4) then
          S.IssuerFP := Slice(vData, 1, 20)
        else if (Length(vData) = 33) and (vData[0] = 6) then
          S.IssuerFP := Slice(vData, 1, 32);
    end;
  end;
end;

/// A post-quantum signature algorithm of RFC 9980 (30 to 34).
function IsPQSignAlg(AAlg: Byte): Boolean;
begin
  Result := AAlg in [CAlgMLDSA65Ed25519..CAlgSLHDSA256s];
end;

/// A composite ML-DSA + EdDSA algorithm (30 or 31).
function IsCompositeSignAlg(AAlg: Byte): Boolean;
begin
  Result := AAlg in [CAlgMLDSA65Ed25519, CAlgMLDSA87Ed448];
end;

/// A composite ML-KEM + ECDH algorithm (35 or 36).
function IsPQKEMAlg(AAlg: Byte): Boolean;
begin
  Result := AAlg in [CAlgMLKEM768X25519, CAlgMLKEM1024X448];
end;

/// The ML-KEM parameter set of algorithm 35 or 36.
function MLKEMParamOf(AAlg: Byte): TRALMLKEMParam;
begin
  if AAlg = CAlgMLKEM1024X448 then
    Result := mlkem1024
  else
    Result := mlkem768;
end;

/// The ML-DSA parameter set of algorithm 30 or 31.
function MLDSAParamOf(AAlg: Byte): TRALMLDSAParam;
begin
  if AAlg = CAlgMLDSA87Ed448 then
    Result := mldsa87
  else
    Result := mldsa65;
end;

/// The SLH-DSA parameter set of algorithm 32, 33 or 34.
function SLHParamOf(AAlg: Byte): TRALSLHDSAParam;
begin
  case AAlg of
    CAlgSLHDSA128s: Result := slhSHAKE_128s;
    CAlgSLHDSA128f: Result := slhSHAKE_128f;
  else
    Result := slhSHAKE_256s;
  end;
end;

/// The octets of the ECDH or EdDSA component (public key, secret key, ciphertext) of 30, 31, 35, 36.
function CurveSizeOf(AAlg: Byte): IntegerRAL;
begin
  case AAlg of
    CAlgMLDSA87Ed448: Result := 57;
    CAlgMLKEM1024X448: Result := 56;
  else
    Result := 32;
  end;
end;

/// The octets of an EdDSA signature of the composite 30 or 31.
function EdDSASigSizeOf(AAlg: Byte): IntegerRAL;
begin
  if AAlg = CAlgMLDSA87Ed448 then
    Result := 114
  else
    Result := 64;
end;

/// The octets of the post-quantum signature of algorithms 30 to 34.
function PQSigSizeOf(AAlg: Byte): IntegerRAL;
begin
  if IsCompositeSignAlg(AAlg) then
    Result := RALMLDSASignatureSize(MLDSAParamOf(AAlg))
  else
    Result := RALSLHDSASignatureSize(SLHParamOf(AAlg));
end;

/// Reads a signature packet body (version 4 or 6).
procedure ParseSig(const ABody: TBytes; out S: TPGPSig);
var
  vPos, vLen: IntegerRAL;
begin
  S.Created := 0;
  S.KeyFlags := -1;
  S.KeyExpire := -1;
  SetLength(S.IssuerID, 0);
  SetLength(S.IssuerFP, 0);
  SetLength(S.Embedded, 0);
  SetLength(S.Mpis, 0);
  SetLength(S.Salt, 0);
  if Length(ABody) < 10 then
    FailPacket('signature');
  S.Version := ABody[0];
  if not (S.Version in [4, 6]) then
    FailUnsupported('signature version ' + StringRAL(IntToStr(S.Version)));
  S.SigType := ABody[1];
  S.PkAlgo := ABody[2];
  S.HashAlgo := ABody[3];
  if S.Version = 6 then
  begin
    if Length(ABody) < 15 then
      FailPacket('signature');
    vLen := Integer(RdBE32(ABody, 4));
    vPos := 8;
  end
  else
  begin
    vLen := RdBE16(ABody, 4);
    vPos := 6;
  end;
  if (vLen < 0) or (vPos + vLen + 2 > Length(ABody)) then
    FailPacket('signature');
  S.Hashed := Slice(ABody, vPos, vLen);
  Inc(vPos, vLen);
  if S.Version = 6 then
  begin
    if vPos + 4 > Length(ABody) then
      FailPacket('signature');
    vLen := Integer(RdBE32(ABody, vPos));
    Inc(vPos, 4);
  end
  else
  begin
    vLen := RdBE16(ABody, vPos);
    Inc(vPos, 2);
  end;
  if (vLen < 0) or (vPos + vLen + 2 > Length(ABody)) then
    FailPacket('signature');
  S.Unhashed := Slice(ABody, vPos, vLen);
  Inc(vPos, vLen);
  S.Left2[0] := ABody[vPos];
  S.Left2[1] := ABody[vPos + 1];
  Inc(vPos, 2);
  if S.Version = 6 then
  begin
    if vPos >= Length(ABody) then
      FailPacket('signature');
    vLen := ABody[vPos];
    Inc(vPos);
    if (vLen <> SaltSizeOf(S.HashAlgo)) or (vPos + vLen > Length(ABody)) then
      FailPacket('signature salt');
    S.Salt := Slice(ABody, vPos, vLen);
    Inc(vPos, vLen);
  end;
  if S.PkAlgo = CAlgEd25519 then
  begin
    if Length(ABody) - vPos <> 64 then
      FailPacket('signature');
    SetLength(S.Mpis, 2);
    S.Mpis[0] := Slice(ABody, vPos, 32);
    S.Mpis[1] := Slice(ABody, vPos + 32, 32);
  end
  else if S.PkAlgo = CAlgEd448 then
  begin
    if Length(ABody) - vPos <> 114 then
      FailPacket('signature');
    SetLength(S.Mpis, 1);
    S.Mpis[0] := Slice(ABody, vPos, 114);
  end
  else if IsPQSignAlg(S.PkAlgo) then
  begin
    { RFC 9980 5.3.1, 6.2.1: fixed lengths, version 6 signatures only }
    if S.Version <> 6 then
      FailPacket('post-quantum signature in a version 4 packet');
    if IsCompositeSignAlg(S.PkAlgo) then
    begin
      if Length(ABody) - vPos <> EdDSASigSizeOf(S.PkAlgo) + PQSigSizeOf(S.PkAlgo) then
        FailPacket('signature');
      SetLength(S.Mpis, 2);
      S.Mpis[0] := Slice(ABody, vPos, EdDSASigSizeOf(S.PkAlgo));
      S.Mpis[1] := Slice(ABody, vPos + EdDSASigSizeOf(S.PkAlgo), PQSigSizeOf(S.PkAlgo));
    end
    else
    begin
      if Length(ABody) - vPos <> PQSigSizeOf(S.PkAlgo) then
        FailPacket('signature');
      SetLength(S.Mpis, 1);
      S.Mpis[0] := Slice(ABody, vPos, PQSigSizeOf(S.PkAlgo));
    end;
  end
  else
    while vPos < Length(ABody) do
    begin
      SetLength(S.Mpis, Length(S.Mpis) + 1);
      S.Mpis[High(S.Mpis)] := MPIRead(ABody, vPos);
    end;
  ParseSubpackets(S.Hashed, True, S);
  ParseSubpackets(S.Unhashed, False, S);
end;

/// A signature subpacket: its length, the type and the data.
function SubPacket(AType: Byte; const AData: TBytes): TBytes;
var
  vLen: IntegerRAL;
begin
  vLen := Length(AData) + 1;
  if vLen < 192 then
    Result := OneByte(vLen)
  else
    Result := Cat(OneByte(((vLen - 192) shr 8) + 192), OneByte((vLen - 192) and $FF));
  Result := Cat(Result, Cat(OneByte(AType), AData));
end;

/// The trailer a signature hashes after its data (RFC 4880 5.2.4, RFC 9580 5.2.4).
function SigTrailer(const S: TPGPSig): TBytes;
var
  vHead: TBytes;
begin
  if S.Version = 6 then
  begin
    vHead := Cat(ConstBytes([6, S.SigType, S.PkAlgo, S.HashAlgo]), Cat(BE32(Length(S.Hashed)), S.Hashed));
    Result := Cat(vHead, Cat(ConstBytes([6, $FF]), BE32(Length(vHead))));
  end
  else
  begin
    vHead := Cat(ConstBytes([4, S.SigType, S.PkAlgo, S.HashAlgo]), Cat(BE16(Length(S.Hashed)), S.Hashed));
    Result := Cat(vHead, Cat(ConstBytes([4, $FF]), BE32(Length(vHead))));
  end;
end;

/// The bytes a key contributes to a certification or binding signature.
function KeyPrefix(AKey: TRALPGPKey): TBytes;
begin
  if AKey.FVersion = 6 then
    Result := Cat(OneByte($9B), Cat(BE32(Length(AKey.FPublicBody)), AKey.FPublicBody))
  else
    Result := Cat(OneByte($99), Cat(BE16(Length(AKey.FPublicBody)), AKey.FPublicBody));
end;

/// The bytes a user ID contributes to a certification signature.
function UserIDPrefix(const AUserID: StringRAL): TBytes;
begin
  Result := Cat(OneByte($B4), Cat(BE32(Length(AUserID)), StrBytes(AUserID)));
end;

/// Whether a key's signature algorithm is the signature's.
function SigAlgoMatches(AKey: TRALPGPKey; const S: TPGPSig): Boolean;
begin
  case AKey.FAlgorithm of
    CAlgRSA, CAlgRSASign:
      Result := S.PkAlgo in [CAlgRSA, CAlgRSASign];
    CAlgEdDSA:
      Result := S.PkAlgo = CAlgEdDSA;
    CAlgEd25519:
      Result := S.PkAlgo = CAlgEd25519;
    CAlgEd448:
      Result := S.PkAlgo = CAlgEd448;
    CAlgMLDSA65Ed25519..CAlgSLHDSA256s:
      Result := S.PkAlgo = AKey.FAlgorithm;
  else
    Result := False;
  end;
end;

/// Checks a signature over APrefix (the data before the trailer) with a public key.
function VerifySig(AKey: TRALPGPKey; const S: TPGPSig; const APrefix: TBytes): Boolean;
var
  vDigest, vSig, vInfo: TBytes;
begin
  Result := False;
  if not SigAlgoMatches(AKey, S) then
    FailUnsupported('signature algorithm ' + StringRAL(IntToStr(S.PkAlgo)));
  if (HashOID(S.HashAlgo) = '') and not (S.HashAlgo in [CHashSHA3_256, CHashSHA3_512]) then
    FailUnsupported('hash algorithm ' + StringRAL(IntToStr(S.HashAlgo)));
  if (S.Version = 6) <> (AKey.FVersion = 6) then
    Exit;
  vDigest := HashBytes(S.HashAlgo, Cat(S.Salt, Cat(APrefix, SigTrailer(S))));
  if (vDigest[0] <> S.Left2[0]) or (vDigest[1] <> S.Left2[1]) then
    Exit;
  if IsPQSignAlg(AKey.FAlgorithm) then
  begin
    { RFC 9980 5.3.1, 6.2.1: a digest of at least 256 bits; a composite needs both }
    if Length(vDigest) < 32 then
      Exit;
    if IsCompositeSignAlg(AKey.FAlgorithm) then
    begin
      if Length(S.Mpis) < 2 then
        Exit;
      if AKey.FAlgorithm = CAlgMLDSA87Ed448 then
        Result := RALEd448Verify(vDigest, S.Mpis[0], AKey.FPoint, nil)
      else
        Result := RALEd25519Verify(vDigest, S.Mpis[0], AKey.FPoint);
      Result := Result and RALMLDSAVerify(MLDSAParamOf(AKey.FAlgorithm), AKey.FKEMPublic,
        vDigest, nil, S.Mpis[1]);
    end
    else
    begin
      if Length(S.Mpis) < 1 then
        Exit;
      Result := RALSLHDSAVerify(SLHParamOf(AKey.FAlgorithm), AKey.FPoint, vDigest, nil, S.Mpis[0]);
    end;
  end
  else if AKey.FAlgorithm = CAlgEd448 then
  begin
    if Length(S.Mpis) < 1 then
      Exit;
    Result := RALEd448Verify(vDigest, S.Mpis[0], AKey.FPoint, nil);
  end
  else if AKey.FAlgorithm in [CAlgEdDSA, CAlgEd25519] then
  begin
    if Length(S.Mpis) < 2 then
      Exit;
    vSig := Cat(PadLeft(S.Mpis[0], 32), PadLeft(S.Mpis[1], 32));
    Result := RALEd25519Verify(vDigest, vSig, AKey.FPoint);
  end
  else
  begin
    if (Length(S.Mpis) < 1) or (HashOID(S.HashAlgo) = '') then
      Exit;
    vSig := PadLeft(S.Mpis[0], (AKey.FRSA.Bits + 7) div 8);
    vInfo := DerSequence([DerAlgorithm(HashOID(S.HashAlgo), DerNull), DerOctetString(vDigest)]);
    Result := AKey.FRSA.VerifyDigestInfo(vInfo, vSig);
  end;
end;

/// The hash a key signs with: SHA-512 for Ed448 (RFC 9580 requires 512 bits), else SHA-256.
function SignHashOf(AKey: TRALPGPKey): Byte;
begin
  if AKey.FAlgorithm in [CAlgEd448, CAlgMLDSA87Ed448, CAlgSLHDSA256s] then
    Result := CHashSHA512
  else
    Result := CHashSHA256;
end;

/// A fresh salt for a v6 signature by AKey; empty for a v4 key.
function NewSigSalt(AKey: TRALPGPKey): TBytes;
begin
  if AKey.FVersion = 6 then
    Result := RandomBytes(SaltSizeOf(SignHashOf(AKey)))
  else
    SetLength(Result, 0);
end;

{ Builds a signature packet body over APrefix with an unlocked secret key: v4 for a
  v4 key, v6 (with ASalt, or a new one) for a v6 key. }
function BuildSig(AKey: TRALPGPKey; ASigType: Byte; const AExtraHashed, APrefix: TBytes;
  ATime: Cardinal; const ASalt: TBytes = nil): TBytes;
var
  vS: TPGPSig;
  vUnhashed, vDigest, vSig, vMpis, vSalt, vPub, vPriv: TBytes;
begin
  if not AKey.FUnlocked then
    raise ERALOpenPGP.Create(emPGPKeyLocked);
  if AKey.FVersion = 6 then
  begin
    vS.Version := 6;
    if Length(ASalt) > 0 then
      vSalt := ASalt
    else
      vSalt := NewSigSalt(AKey);
  end
  else
  begin
    vS.Version := 4;
    SetLength(vSalt, 0);
  end;
  vS.SigType := ASigType;
  if (AKey.FAlgorithm in [CAlgEdDSA, CAlgEd25519, CAlgEd448]) or IsPQSignAlg(AKey.FAlgorithm) then
    vS.PkAlgo := AKey.FAlgorithm
  else
    vS.PkAlgo := CAlgRSA;
  vS.HashAlgo := SignHashOf(AKey);
  vS.Hashed := Cat(SubPacket(2, BE32(ATime)), Cat(SubPacket(33, Cat(OneByte(AKey.FVersion), AKey.FFingerprint)),
    AExtraHashed));
  if AKey.FVersion = 6 then
    SetLength(vUnhashed, 0)
  else
    vUnhashed := SubPacket(16, KeyIDOf(AKey.FFingerprint));
  vS.Salt := vSalt;
  vDigest := HashBytes(vS.HashAlgo, Cat(vSalt, Cat(APrefix, SigTrailer(vS))));
  if IsPQSignAlg(AKey.FAlgorithm) then
  begin
    if IsCompositeSignAlg(AKey.FAlgorithm) then
    begin
      if AKey.FAlgorithm = CAlgMLDSA87Ed448 then
        vSig := RALEd448Sign(vDigest, AKey.FSeed, nil)
      else
        vSig := RALEd25519Sign(vDigest, AKey.FSeed);
      RALMLDSAKeyGenInternal(MLDSAParamOf(AKey.FAlgorithm), AKey.FKEMSeed, vPub, vPriv);
      vMpis := Cat(vSig, RALMLDSASign(MLDSAParamOf(AKey.FAlgorithm), vPriv, vDigest, nil));
    end
    else
      vMpis := RALSLHDSASign(SLHParamOf(AKey.FAlgorithm), AKey.FSeed, vDigest, nil);
  end
  else if AKey.FAlgorithm = CAlgEd448 then
    vMpis := RALEd448Sign(vDigest, AKey.FSeed, nil)
  else if AKey.FAlgorithm in [CAlgEdDSA, CAlgEd25519] then
  begin
    vSig := RALEd25519Sign(vDigest, AKey.FSeed);
    if AKey.FAlgorithm = CAlgEd25519 then
      vMpis := vSig
    else
      vMpis := Cat(MPIWrite(Slice(vSig, 0, 32)), MPIWrite(Slice(vSig, 32, 32)));
  end
  else if AKey.FAlgorithm in [CAlgRSA, CAlgRSASign] then
    vMpis := MPIWrite(AKey.FRSA.SignDigest(vDigest))
  else
    FailUnsupported('signing with algorithm ' + StringRAL(IntToStr(AKey.FAlgorithm)));
  if AKey.FVersion = 6 then
  begin
    Result := Cat(ConstBytes([6, vS.SigType, vS.PkAlgo, vS.HashAlgo]), Cat(BE32(Length(vS.Hashed)), vS.Hashed));
    Result := Cat(Result, Cat(BE32(Length(vUnhashed)), vUnhashed));
    Result := Cat(Result, Cat(Slice(vDigest, 0, 2), Cat(OneByte(Length(vSalt)), Cat(vSalt, vMpis))));
  end
  else
  begin
    Result := Cat(ConstBytes([4, vS.SigType, vS.PkAlgo, vS.HashAlgo]), Cat(BE16(Length(vS.Hashed)), vS.Hashed));
    Result := Cat(Result, Cat(BE16(Length(vUnhashed)), vUnhashed));
    Result := Cat(Result, Cat(Slice(vDigest, 0, 2), vMpis));
  end;
end;

{ ---------------------------------------------------------------- TRALPGPKey }

type
  /// An ML-KEM-768 key expanded from its seed.
  TKEMKeyPair = record
    PubKey: TBytes;
    SecKey: TBytes;
  end;

/// Expands the 64-octet seed d || z of the ML-KEM key of algorithm 35 or 36 (RFC 9980 4.3.2.2).
function KEMExpand(AAlg: Byte; const ASeed: TBytes): TKEMKeyPair;
begin
  RALMLKEMKeyGenInternal(MLKEMParamOf(AAlg), Slice(ASeed, 0, 32), Slice(ASeed, 32, 32),
    Result.PubKey, Result.SecKey);
end;

/// The key encryption key of an ML-KEM + ECDH composite (RFC 9980 4.2.1).
function CompositeKEK(AAlg: Byte; const AMLKEMShare, AECDHShare, AECDHCipher,
  AECDHPublic: TBytes): TBytes;
begin
  Result := RALSHA3_256(Cat(Cat(Cat(AMLKEMShare, AECDHShare), Cat(AECDHCipher, AECDHPublic)),
    Cat(OneByte(AAlg), Cat(StrBytes(CCompositeDomSep),
    OneByte(Length(CCompositeDomSep))))));
end;

destructor TRALPGPKey.Destroy;
begin
  FRSA.Free;
  inherited Destroy;
end;

procedure TRALPGPKey.BuildRSA;
var
  vN, vE, vD, vP, vQ: TRALBigNum;
  vDER: TBytes;
begin
  FreeAndNil(FRSA);
  vN := BigFromBytes(FN);
  vE := BigFromBytes(FE);
  if Length(FD) = 0 then
  begin
    vDER := DerSequence([DerAlgorithm(OID_RSA_ENCRYPTION, DerNull),
      DerBitString(DerSequence([DerInteger(vN), DerInteger(vE)]))]);
    FRSA := TRALRSAKey.FromPublicKeyInfo(vDER);
    Exit;
  end;
  vD := BigFromBytes(FD);
  vP := BigFromBytes(FP);
  vQ := BigFromBytes(FQ);
  vDER := DerSequence([DerIntegerValue(0), DerInteger(vN), DerInteger(vE), DerInteger(vD),
    DerInteger(vP), DerInteger(vQ), DerInteger(BigMod(vD, BigSubCardinal(vP, 1))),
    DerInteger(BigMod(vD, BigSubCardinal(vQ, 1))), DerInteger(BigModInverse(vQ, vP))]);
  FRSA := TRALRSAKey.FromPKCS1(vDER);
end;

procedure TRALPGPKey.Compose;
var
  vBody, vMat: TBytes;
begin
  if FVersion = 0 then
    FVersion := 4;
  SetLength(vMat, 0);
  case FAlgorithm of
    CAlgRSA, CAlgRSAEnc, CAlgRSASign:
      vMat := Cat(MPIWrite(FN), MPIWrite(FE));
    CAlgEdDSA:
      vMat := Cat(OneByte(Length(COIDEd25519)), Cat(ConstBytes(COIDEd25519),
        MPIWrite(Cat(OneByte($40), FPoint))));
    CAlgECDH:
      vMat := Cat(OneByte(Length(COIDCurve25519)), Cat(ConstBytes(COIDCurve25519),
        Cat(MPIWrite(Cat(OneByte($40), FPoint)), ConstBytes([3, 1, FKDFHash, FKDFSym]))));
    CAlgEd25519, CAlgX25519, CAlgEd448, CAlgX448:
      vMat := FPoint;
    CAlgMLKEM768X25519, CAlgMLKEM1024X448, CAlgMLDSA65Ed25519, CAlgMLDSA87Ed448:
      vMat := Cat(FPoint, FKEMPublic);
    CAlgSLHDSA128s, CAlgSLHDSA128f, CAlgSLHDSA256s:
      vMat := FPoint;
  end;
  if FVersion = 6 then
    vBody := Cat(ConstBytes([6]), Cat(BE32(FCreated), Cat(OneByte(FAlgorithm), Cat(BE32(Length(vMat)), vMat))))
  else
    vBody := Cat(OneByte(4), Cat(BE32(FCreated), Cat(OneByte(FAlgorithm), vMat)));
  FPublicBody := vBody;
  if FVersion = 6 then
    FFingerprint := HashBytes(CHashSHA256, Cat(OneByte($9B), Cat(BE32(Length(vBody)), vBody)))
  else
    FFingerprint := RALSHA1Bytes(Cat(OneByte($99), Cat(BE16(Length(vBody)), vBody)));
end;

function TRALPGPKey.GetCanEncrypt: Boolean;
begin
  Result := FAlgorithm in [CAlgRSA, CAlgRSAEnc, CAlgECDH, CAlgX25519, CAlgX448, CAlgMLKEM768X25519,
    CAlgMLKEM1024X448];
  if Result and (FFlags >= 0) then
    Result := (FFlags and $0C) <> 0;
end;

function TRALPGPKey.GetCanSign: Boolean;
begin
  Result := FSignOK and ((FAlgorithm in [CAlgRSA, CAlgRSASign, CAlgEdDSA, CAlgEd25519, CAlgEd448]) or
    IsPQSignAlg(FAlgorithm));
  if Result and (FFlags >= 0) then
    Result := (FFlags and $02) <> 0;
end;

function TRALPGPKey.GetCreated: TDateTime;
begin
  Result := FromUnix(FCreated);
end;

function TRALPGPKey.GetFingerprint: StringRAL;
begin
  Result := HexOf(FFingerprint);
end;

function TRALPGPKey.GetHasSecret: Boolean;
begin
  Result := Length(FSecretTail) > 0;
end;

function TRALPGPKey.GetIsLocked: Boolean;
begin
  Result := (Length(FSecretTail) > 0) and not FUnlocked;
end;

function TRALPGPKey.GetKeyID: StringRAL;
begin
  Result := HexOf(KeyIDOf(FFingerprint));
end;

procedure TRALPGPKey.LoadMaterial(const APlain: TBytes);
var
  vSize: IntegerRAL;
  vPub, vPQPub, vPQPriv: TBytes;
  vPos: IntegerRAL;
begin
  vPos := 0;
  case FAlgorithm of
    CAlgRSA, CAlgRSAEnc, CAlgRSASign:
      begin
        FD := MPIRead(APlain, vPos);
        FP := MPIRead(APlain, vPos);
        FQ := MPIRead(APlain, vPos);
        FU := MPIRead(APlain, vPos);
        BuildRSA;
      end;
    CAlgEdDSA:
      begin
        FSeed := PadLeft(MPIRead(APlain, vPos), 32);
        if not SameBytes(RALEd25519PublicKey(FSeed), FPoint) then
          raise ERALOpenPGP.Create(emPGPBadPassphrase);
      end;
    CAlgECDH:
      begin
        FSeed := Reverse(PadLeft(MPIRead(APlain, vPos), 32));
        if not SameBytes(RALX25519Base(FSeed), FPoint) then
          raise ERALOpenPGP.Create(emPGPBadPassphrase);
      end;
    CAlgEd25519:
      begin
        if (Length(APlain) <> 32) or not SameBytes(RALEd25519PublicKey(APlain), FPoint) then
          raise ERALOpenPGP.Create(emPGPBadPassphrase);
        FSeed := Slice(APlain, 0, 32);
      end;
    CAlgX25519:
      begin
        if (Length(APlain) <> 32) or not SameBytes(RALX25519Base(APlain), FPoint) then
          raise ERALOpenPGP.Create(emPGPBadPassphrase);
        FSeed := Slice(APlain, 0, 32);
      end;
    CAlgX448:
      begin
        if (Length(APlain) <> 56) or not SameBytes(RALX448Base(APlain), FPoint) then
          raise ERALOpenPGP.Create(emPGPBadPassphrase);
        FSeed := Slice(APlain, 0, 56);
      end;
    CAlgEd448:
      begin
        if (Length(APlain) <> 57) or not SameBytes(RALEd448PublicKey(APlain), FPoint) then
          raise ERALOpenPGP.Create(emPGPBadPassphrase);
        FSeed := Slice(APlain, 0, 57);
      end;
    CAlgMLKEM768X25519, CAlgMLKEM1024X448:
      begin
        vSize := CurveSizeOf(FAlgorithm);
        if Length(APlain) <> vSize + 64 then
          raise ERALOpenPGP.Create(emPGPBadPassphrase);
        FSeed := Slice(APlain, 0, vSize);
        FKEMSeed := Slice(APlain, vSize, 64);
        if FAlgorithm = CAlgMLKEM1024X448 then
          vPub := RALX448Base(FSeed)
        else
          vPub := RALX25519Base(FSeed);
        if not SameBytes(vPub, FPoint) or
          not SameBytes(KEMExpand(FAlgorithm, FKEMSeed).PubKey, FKEMPublic) then
          raise ERALOpenPGP.Create(emPGPBadPassphrase);
      end;
    CAlgMLDSA65Ed25519, CAlgMLDSA87Ed448:
      begin
        vSize := CurveSizeOf(FAlgorithm);
        if Length(APlain) <> vSize + 32 then
          raise ERALOpenPGP.Create(emPGPBadPassphrase);
        FSeed := Slice(APlain, 0, vSize);
        FKEMSeed := Slice(APlain, vSize, 32);
        if FAlgorithm = CAlgMLDSA87Ed448 then
          vPub := RALEd448PublicKey(FSeed)
        else
          vPub := RALEd25519PublicKey(FSeed);
        RALMLDSAKeyGenInternal(MLDSAParamOf(FAlgorithm), FKEMSeed, vPQPub, vPQPriv);
        if not SameBytes(vPub, FPoint) or not SameBytes(vPQPub, FKEMPublic) then
          raise ERALOpenPGP.Create(emPGPBadPassphrase);
      end;
    CAlgSLHDSA128s, CAlgSLHDSA128f, CAlgSLHDSA256s:
      begin
        vSize := RALSLHDSAPrivateKeySize(SLHParamOf(FAlgorithm));
        if (Length(APlain) <> vSize) or not SameBytes(Slice(APlain, vSize div 2, vSize div 2), FPoint) then
          raise ERALOpenPGP.Create(emPGPBadPassphrase);
        FSeed := Slice(APlain, 0, vSize);
      end;
  end;
end;

function TRALPGPKey.MaterialBytes: TBytes;
begin
  case FAlgorithm of
    CAlgRSA, CAlgRSAEnc, CAlgRSASign:
      Result := Cat(Cat(MPIWrite(FD), MPIWrite(FP)), Cat(MPIWrite(FQ), MPIWrite(FU)));
    CAlgEdDSA:
      Result := MPIWrite(FSeed);
    CAlgECDH:
      Result := MPIWrite(Reverse(FSeed));
    CAlgEd25519, CAlgX25519, CAlgEd448, CAlgX448:
      Result := FSeed;
    CAlgMLKEM768X25519, CAlgMLKEM1024X448, CAlgMLDSA65Ed25519, CAlgMLDSA87Ed448:
      Result := Cat(FSeed, FKEMSeed);
    CAlgSLHDSA128s, CAlgSLHDSA128f, CAlgSLHDSA256s:
      Result := FSeed;
  else
    SetLength(Result, 0);
  end;
end;

procedure TRALPGPKey.Parse(const ABody: TBytes; AIsSub, AWithSecret: Boolean);
var
  vPos, vEnd, vSize, vPQ: IntegerRAL;
  vLen: Byte;
  vOID, vQ: TBytes;
begin
  FIsSub := AIsSub;
  FSignOK := not AIsSub;
  FFlags := -1;
  if Length(ABody) < 6 then
    FailKey('too short');
  if not (ABody[0] in [4, 6]) then
    FailUnsupported('key version ' + StringRAL(IntToStr(ABody[0])));
  FVersion := ABody[0];
  FCreated := RdBE32(ABody, 1);
  FAlgorithm := ABody[5];
  vPos := 6;
  vEnd := Length(ABody);
  if FVersion = 6 then
  begin
    if Length(ABody) < 10 then
      FailKey('too short');
    vEnd := 10 + Integer(RdBE32(ABody, 6));
    if (vEnd < 10) or (vEnd > Length(ABody)) then
      FailKey('truncated');
    vPos := 10;
    { RFC 9580 9.1: the legacy ECDH and EdDSA are not for version 6 keys }
    if FAlgorithm in [CAlgECDH, CAlgEdDSA] then
      FailUnsupported('public key algorithm ' + StringRAL(IntToStr(FAlgorithm)) + ' in a version 6 key');
  end
  else if FAlgorithm in [CAlgMLDSA65Ed25519..CAlgSLHDSA256s, CAlgMLKEM1024X448] then
    { RFC 9980 3.5: only ML-KEM-768 + X25519 may sit in a version 4 key }
    FailUnsupported('public key algorithm ' + StringRAL(IntToStr(FAlgorithm)) + ' in a version 4 key');
  case FAlgorithm of
    CAlgRSA, CAlgRSAEnc, CAlgRSASign:
      begin
        FN := MPIRead(ABody, vPos);
        FE := MPIRead(ABody, vPos);
      end;
    CAlgEdDSA, CAlgECDH:
      begin
        vLen := ABody[vPos];
        Inc(vPos);
        if vPos + vLen > Length(ABody) then
          FailKey('truncated');
        vOID := Slice(ABody, vPos, vLen);
        Inc(vPos, vLen);
        if ((FAlgorithm = CAlgEdDSA) and not SameBytes(vOID, ConstBytes(COIDEd25519))) or
          ((FAlgorithm = CAlgECDH) and not SameBytes(vOID, ConstBytes(COIDCurve25519))) then
          FailUnsupported('curve');
        vQ := MPIRead(ABody, vPos);
        if (Length(vQ) <> 33) or (vQ[0] <> $40) then
          FailKey('point');
        FPoint := Slice(vQ, 1, 32);
        if FAlgorithm = CAlgECDH then
        begin
          if (vPos + 4 > Length(ABody)) or (ABody[vPos] <> 3) or (ABody[vPos + 1] <> 1) then
            FailKey('KDF parameters');
          FKDFHash := ABody[vPos + 2];
          FKDFSym := ABody[vPos + 3];
          Inc(vPos, 4);
        end;
      end;
    CAlgEd25519, CAlgX25519:
      begin
        if vPos + 32 > vEnd then
          FailKey('truncated');
        FPoint := Slice(ABody, vPos, 32);
        Inc(vPos, 32);
      end;
    CAlgX448:
      begin
        if vPos + 56 > vEnd then
          FailKey('truncated');
        FPoint := Slice(ABody, vPos, 56);
        Inc(vPos, 56);
      end;
    CAlgEd448:
      begin
        if vPos + 57 > vEnd then
          FailKey('truncated');
        FPoint := Slice(ABody, vPos, 57);
        Inc(vPos, 57);
      end;
    CAlgMLKEM768X25519, CAlgMLKEM1024X448:
      begin
        vSize := CurveSizeOf(FAlgorithm);
        vPQ := RALMLKEMEncapsKeySize(MLKEMParamOf(FAlgorithm));
        if vPos + vSize + vPQ > vEnd then
          FailKey('truncated');
        FPoint := Slice(ABody, vPos, vSize);
        FKEMPublic := Slice(ABody, vPos + vSize, vPQ);
        Inc(vPos, vSize + vPQ);
        if not RALMLKEMCheckEncapsKey(MLKEMParamOf(FAlgorithm), FKEMPublic) then
          FailKey('ML-KEM public key');
      end;
    CAlgMLDSA65Ed25519, CAlgMLDSA87Ed448:
      begin
        vSize := CurveSizeOf(FAlgorithm);
        vPQ := RALMLDSAPublicKeySize(MLDSAParamOf(FAlgorithm));
        if vPos + vSize + vPQ > vEnd then
          FailKey('truncated');
        FPoint := Slice(ABody, vPos, vSize);
        FKEMPublic := Slice(ABody, vPos + vSize, vPQ);
        Inc(vPos, vSize + vPQ);
      end;
    CAlgSLHDSA128s, CAlgSLHDSA128f, CAlgSLHDSA256s:
      begin
        vSize := RALSLHDSAPublicKeySize(SLHParamOf(FAlgorithm));
        if vPos + vSize > vEnd then
          FailKey('truncated');
        FPoint := Slice(ABody, vPos, vSize);
        Inc(vPos, vSize);
      end;
  else
    FailUnsupported('public key algorithm ' + StringRAL(IntToStr(FAlgorithm)));
  end;
  if (FVersion = 6) and (vPos <> vEnd) then
    FailKey('key material length');
  FPublicBody := Slice(ABody, 0, vPos);
  if AWithSecret then
    FSecretTail := Slice(ABody, vPos, Length(ABody) - vPos)
  else
    SetLength(FSecretTail, 0);
  if FVersion = 6 then
    FFingerprint := HashBytes(CHashSHA256, Cat(OneByte($9B), Cat(BE32(Length(FPublicBody)), FPublicBody)))
  else
    FFingerprint := RALSHA1Bytes(Cat(OneByte($99), Cat(BE16(Length(FPublicBody)), FPublicBody)));
  if FAlgorithm in [CAlgRSA, CAlgRSAEnc, CAlgRSASign] then
    BuildRSA;
end;

procedure TRALPGPKey.Protect(const APassphrase: StringRAL);
var
  vPlain, vSalt, vIV, vKey, vData, vS2K, vAD: TBytes;
  vArgon: TRALPGPArgon2;
  vTag: Byte;
begin
  if not FUnlocked then
    raise ERALOpenPGP.Create(emPGPKeyLocked);
  vPlain := MaterialBytes;
  if (APassphrase = '') and (FVersion = 6) then
    FSecretTail := Cat(OneByte(0), vPlain)
  else if APassphrase = '' then
    FSecretTail := Cat(OneByte(0), Cat(vPlain, BE16(Checksum16(vPlain))))
  else if FVersion = 6 then
  begin
    { RFC 9580: AEAD (OCB) with an Argon2 S2K (RFC 9106's second recommendation:
      3 passes, 4 lanes, 64 MiB) and the key encryption key from HKDF }
    if FIsSub then
      vTag := CTagSecSub
    else
      vTag := CTagSecKey;
    vArgon.Salt := RandomBytes(16);
    vArgon.Passes := 3;
    vArgon.Parallelism := 4;
    vArgon.MemoryExp := 16;
    vS2K := Cat(OneByte(4), Cat(vArgon.Salt, ConstBytes([vArgon.Passes, vArgon.Parallelism, vArgon.MemoryExp])));
    vKey := RALPGPKeyKEK(RALPGPS2KArgon2(vArgon, StrBytes(APassphrase), SymKeySize(CSymAES256)),
      vTag, FVersion, CSymAES256, PGP_AEAD_OCB);
    vIV := RandomBytes(RALPGPAEADNonceSize(PGP_AEAD_OCB));
    vAD := Cat(OneByte($C0 or vTag), FPublicBody);
    vData := RALPGPAEADSeal(PGP_AEAD_OCB, vKey, vIV, vAD, vPlain);
    FSecretTail := Cat(ConstBytes([253, 3 + Length(vS2K) + Length(vIV), CSymAES256, PGP_AEAD_OCB,
      Length(vS2K)]), Cat(vS2K, Cat(vIV, vData)));
  end
  else
  begin
    vSalt := RandomBytes(8);
    vIV := RandomBytes(16);
    vKey := S2KDerive(CHashSHA256, 3, vSalt, CS2KCountByte, StrBytes(APassphrase), 32);
    vData := Cat(vPlain, RALSHA1Bytes(vPlain));
    CFBCrypt(vKey, vIV, vData, True);
    FSecretTail := Cat(ConstBytes([254, CSymAES256, 3, CHashSHA256]),
      Cat(vSalt, Cat(OneByte(CS2KCountByte), Cat(vIV, vData))));
  end;
end;

function TRALPGPKey.UnlockAEAD(const APassphrase: StringRAL): TBytes;
var
  vPos, vS2KEnd, vIVLen, vKeyLen: IntegerRAL;
  vSym, vAEAD, vMode, vHash, vCount, vTag: Byte;
  vS2KLen: IntegerRAL;
  vSalt, vKey, vIV, vAD, vData: TBytes;
  vArgon: TRALPGPArgon2;
begin
  if APassphrase = '' then
    raise ERALOpenPGP.Create(emPGPKeyLocked);
  vPos := 1;
  if FVersion = 6 then
  begin
    if 2 + FSecretTail[1] > Length(FSecretTail) then
      FailKey('secret part');
    Inc(vPos);
  end;
  if vPos + 3 > Length(FSecretTail) then
    FailKey('secret part');
  vSym := FSecretTail[vPos];
  vAEAD := FSecretTail[vPos + 1];
  Inc(vPos, 2);
  if (SymKeySize(vSym) = 0) or (RALPGPAEADNonceSize(vAEAD) = 0) then
    FailUnsupported('secret key cipher ' + StringRAL(IntToStr(vSym)) + ' with AEAD ' + StringRAL(IntToStr(vAEAD)));
  vS2KLen := 0;
  vS2KEnd := 0;
  if FVersion = 6 then
  begin
    vS2KLen := FSecretTail[vPos];
    Inc(vPos);
  end;
  vMode := FSecretTail[vPos];
  vKeyLen := SymKeySize(vSym);
  case vMode of
    3:
      begin
        if vPos + 11 > Length(FSecretTail) then
          FailKey('secret part');
        vHash := FSecretTail[vPos + 1];
        vSalt := Slice(FSecretTail, vPos + 2, 8);
        vCount := FSecretTail[vPos + 10];
        vS2KEnd := vPos + 11;
        vKey := S2KDerive(vHash, 3, vSalt, vCount, StrBytes(APassphrase), vKeyLen);
      end;
    4:
      begin
        if vPos + 20 > Length(FSecretTail) then
          FailKey('secret part');
        vArgon.Salt := Slice(FSecretTail, vPos + 1, 16);
        vArgon.Passes := FSecretTail[vPos + 17];
        vArgon.Parallelism := FSecretTail[vPos + 18];
        vArgon.MemoryExp := FSecretTail[vPos + 19];
        vS2KEnd := vPos + 20;
        vKey := RALPGPS2KArgon2(vArgon, StrBytes(APassphrase), vKeyLen);
      end;
  else
    FailUnsupported('S2K type ' + StringRAL(IntToStr(vMode)) + ' for AEAD protection');
  end;
  if (FVersion = 6) and (vS2KEnd - vPos <> vS2KLen) then
    FailKey('secret part');
  vIVLen := RALPGPAEADNonceSize(vAEAD);
  if vS2KEnd + vIVLen + 16 > Length(FSecretTail) then
    FailKey('secret part');
  vIV := Slice(FSecretTail, vS2KEnd, vIVLen);
  vData := Slice(FSecretTail, vS2KEnd + vIVLen, Length(FSecretTail) - vS2KEnd - vIVLen);
  if FIsSub then
    vTag := CTagSecSub
  else
    vTag := CTagSecKey;
  vKey := RALPGPKeyKEK(vKey, vTag, FVersion, vSym, vAEAD);
  vAD := Cat(OneByte($C0 or vTag), FPublicBody);
  if not RALPGPAEADOpen(vAEAD, vKey, vIV, vAD, vData, Result) then
    raise ERALOpenPGP.Create(emPGPBadPassphrase);
end;

procedure TRALPGPKey.Unlock(const APassphrase: StringRAL);
var
  vSym, vMode, vHash, vCount: Byte;
  vSalt, vIV, vKey, vData, vPlain: TBytes;
  vPos: IntegerRAL;
begin
  if Length(FSecretTail) = 0 then
    raise ERALOpenPGP.Create(emPGPNoSecretKey);
  if FUnlocked then
    Exit;
  vCount := 0;
  SetLength(vSalt, 0);
  case FSecretTail[0] of
    0:
      if FVersion = 6 then
      begin
        if Length(FSecretTail) < 2 then
          FailKey('secret part');
        vPlain := Slice(FSecretTail, 1, Length(FSecretTail) - 1);
      end
      else
      begin
        if Length(FSecretTail) < 3 then
          FailKey('secret part');
        vPlain := Slice(FSecretTail, 1, Length(FSecretTail) - 3);
        if Checksum16(vPlain) <> RdBE16(FSecretTail, Length(FSecretTail) - 2) then
          FailKey('secret checksum');
      end;
    253:
      vPlain := UnlockAEAD(APassphrase);
    254, 255:
      begin
        if FVersion = 6 then
          FailUnsupported('CFB protection of a version 6 secret key');
        if Length(FSecretTail) < 4 then
          FailKey('secret part');
        vSym := FSecretTail[1];
        if SymKeySize(vSym) = 0 then
          FailUnsupported('secret key cipher ' + StringRAL(IntToStr(vSym)));
        vMode := FSecretTail[2];
        vPos := 3;
        if not (vMode in [0, 1, 3]) then
          FailUnsupported('S2K type ' + StringRAL(IntToStr(vMode)));
        vHash := FSecretTail[vPos];
        Inc(vPos);
        if vMode in [1, 3] then
        begin
          vSalt := Slice(FSecretTail, vPos, 8);
          Inc(vPos, 8);
        end;
        if vMode = 3 then
        begin
          vCount := FSecretTail[vPos];
          Inc(vPos);
        end;
        if vPos + 16 > Length(FSecretTail) then
          FailKey('secret part');
        if APassphrase = '' then
          raise ERALOpenPGP.Create(emPGPKeyLocked);
        vIV := Slice(FSecretTail, vPos, 16);
        Inc(vPos, 16);
        vData := Slice(FSecretTail, vPos, Length(FSecretTail) - vPos);
        vKey := S2KDerive(vHash, vMode, vSalt, vCount, StrBytes(APassphrase), SymKeySize(vSym));
        CFBCrypt(vKey, vIV, vData, False);
        if FSecretTail[0] = 254 then
        begin
          if Length(vData) < 20 then
            raise ERALOpenPGP.Create(emPGPBadPassphrase);
          vPlain := Slice(vData, 0, Length(vData) - 20);
          if not SameBytes(RALSHA1Bytes(vPlain), Slice(vData, Length(vData) - 20, 20)) then
            raise ERALOpenPGP.Create(emPGPBadPassphrase);
        end
        else
        begin
          if Length(vData) < 2 then
            raise ERALOpenPGP.Create(emPGPBadPassphrase);
          vPlain := Slice(vData, 0, Length(vData) - 2);
          if Checksum16(vPlain) <> RdBE16(vData, Length(vData) - 2) then
            raise ERALOpenPGP.Create(emPGPBadPassphrase);
        end;
      end;
  else
    FailUnsupported('secret key protection ' + StringRAL(IntToStr(FSecretTail[0])));
  end;
  LoadMaterial(vPlain);
  FUnlocked := True;
end;

function TRALPGPKey.Expired(AWhen: TDateTime): Boolean;
begin
  if AWhen = 0 then
    AWhen := RALNowUTC;
  Result := (FExpire > 0) and (Int64RAL(ToUnix(AWhen)) > Int64RAL(FCreated) + FExpire);
end;

{ ---------------------------------------------------------------- TRALPGPCert }

/// The e-mail address of a user ID: in angle brackets, or the whole text with an at sign.
function EmailOf(const AUserID: StringRAL): StringRAL;
var
  vOpen, vClose: IntegerRAL;
begin
  Result := '';
  vOpen := RALMailPos('<', AUserID);
  vClose := RALMailPos('>', AUserID);
  if (vOpen > 0) and (vClose > vOpen) then
    Result := Copy(AUserID, vOpen + 1, vClose - vOpen - 1)
  else if RALMailPos('@', AUserID) > 0 then
    Result := AUserID;
end;

/// Takes the flags and expiry of a verified self-signature into AKey when it is the newest.
procedure ApplySig(AKey: TRALPGPKey; const ASig: TPGPSig);
begin
  if ASig.Created >= AKey.FSigTime then
  begin
    if ASig.KeyFlags >= 0 then
      AKey.FFlags := ASig.KeyFlags;
    if ASig.KeyExpire >= 0 then
      AKey.FExpire := ASig.KeyExpire;
    AKey.FSigTime := ASig.Created;
  end;
end;

{ Whether the signature ASig, made by AKey, checks over APrefix; False also
  for an algorithm or hash this unit does not know. }
function SigChecks(AKey: TRALPGPKey; const ASig: TPGPSig; const APrefix: TBytes): Boolean;
begin
  try
    Result := VerifySig(AKey, ASig, APrefix);
  except
    on ERALException do
      Result := False;
  end;
end;

constructor TRALPGPCert.Create;
begin
  inherited Create;
  FKeys := TList.Create;
  FUserIDs := TStringList.Create;
end;

destructor TRALPGPCert.Destroy;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to FKeys.Count - 1 do
    TObject(FKeys[vInt]).Free;
  FKeys.Free;
  FUserIDs.Free;
  inherited Destroy;
end;

function TRALPGPCert.AddKey(AKey: TRALPGPKey): IntegerRAL;
begin
  Result := FKeys.Add(AKey);
  SetLength(FNodes, Length(FNodes) + 1);
  FNodes[High(FNodes)].Tag := CTagPubKey;
  SetLength(FNodes[High(FNodes)].Body, 0);
  FNodes[High(FNodes)].KeyIdx := Result;
end;

procedure TRALPGPCert.AddNode(ATag: Byte; const ABody: TBytes);
begin
  SetLength(FNodes, Length(FNodes) + 1);
  FNodes[High(FNodes)].Tag := ATag;
  FNodes[High(FNodes)].Body := ABody;
  FNodes[High(FNodes)].KeyIdx := -1;
  if ATag = CTagUserID then
    FUserIDs.Add(string(RALBytesToString(ABody)));
end;

function TRALPGPCert.PacketBytes(ASecret: Boolean): TBytes;
var
  vOut: TMemoryStream;
  vInt: IntegerRAL;
  vKey: TRALPGPKey;
  vTag: Byte;
begin
  vOut := TMemoryStream.Create;
  try
    for vInt := 0 to High(FNodes) do
      if FNodes[vInt].KeyIdx >= 0 then
      begin
        vKey := TRALPGPKey(FKeys[FNodes[vInt].KeyIdx]);
        if ASecret and vKey.GetHasSecret then
        begin
          if vKey.FIsSub then
            vTag := CTagSecSub
          else
            vTag := CTagSecKey;
          PutBytes(vOut, RALPGPWritePacket(vTag, Cat(vKey.FPublicBody, vKey.FSecretTail)));
        end
        else
        begin
          if vKey.FIsSub then
            vTag := CTagPubSub
          else
            vTag := CTagPubKey;
          PutBytes(vOut, RALPGPWritePacket(vTag, vKey.FPublicBody));
        end;
      end
      else
        PutBytes(vOut, RALPGPWritePacket(FNodes[vInt].Tag, FNodes[vInt].Body));
    Result := StreamBytes(vOut);
  finally
    vOut.Free;
  end;
end;

function TRALPGPCert.GetEmail: StringRAL;
var
  vInt: IntegerRAL;
begin
  Result := '';
  for vInt := 0 to FUserIDs.Count - 1 do
  begin
    Result := EmailOf(StringRAL(FUserIDs[vInt]));
    if Result <> '' then
      Exit;
  end;
end;

function TRALPGPCert.GetFingerprint: StringRAL;
begin
  Result := GetPrimary.GetFingerprint;
end;

function TRALPGPCert.GetHasSecret: Boolean;
var
  vInt: IntegerRAL;
begin
  Result := False;
  for vInt := 0 to FKeys.Count - 1 do
    if TRALPGPKey(FKeys[vInt]).GetHasSecret then
      Result := True;
end;

function TRALPGPCert.GetIsLocked: Boolean;
var
  vInt: IntegerRAL;
begin
  Result := False;
  for vInt := 0 to FKeys.Count - 1 do
    if TRALPGPKey(FKeys[vInt]).GetIsLocked then
      Result := True;
end;

function TRALPGPCert.GetKey(AIndex: IntegerRAL): TRALPGPKey;
begin
  Result := TRALPGPKey(FKeys[AIndex]);
end;

function TRALPGPCert.GetKeyCount: IntegerRAL;
begin
  Result := FKeys.Count;
end;

function TRALPGPCert.GetKeyID: StringRAL;
begin
  Result := GetPrimary.GetKeyID;
end;

function TRALPGPCert.GetPrimary: TRALPGPKey;
begin
  Result := TRALPGPKey(FKeys[0]);
end;

function TRALPGPCert.EncryptionKey: TRALPGPKey;
var
  vInt: IntegerRAL;
  vKey: TRALPGPKey;
  vNow: TDateTime;
begin
  Result := nil;
  vNow := RALNowUTC;
  if GetPrimary.FRevoked or GetPrimary.Expired(vNow) then
    Exit;
  for vInt := FKeys.Count - 1 downto 1 do
  begin
    vKey := TRALPGPKey(FKeys[vInt]);
    if vKey.GetCanEncrypt and not vKey.FRevoked and not vKey.Expired(vNow) then
    begin
      Result := vKey;
      Exit;
    end;
  end;
  if GetPrimary.GetCanEncrypt then
    Result := GetPrimary;
end;

function TRALPGPCert.FindKey(const AKeyID: TBytes): TRALPGPKey;
var
  vInt: IntegerRAL;
begin
  Result := nil;
  for vInt := 0 to FKeys.Count - 1 do
    if SameBytes(KeyIDOf(TRALPGPKey(FKeys[vInt]).FFingerprint), AKeyID) then
    begin
      Result := TRALPGPKey(FKeys[vInt]);
      Exit;
    end;
end;

procedure TRALPGPCert.Load(const APackets: TRALPGPPackets; AFrom, ATo: IntegerRAL);
var
  vPrimary, vSub: TRALPGPKey;
  vStart, vEnd, vInt, vIdx: IntegerRAL;
  vTag, vMark: Byte;
  vSig, vBack: TPGPSig;
  vKeep: array of Boolean;
  vPrefix: TBytes;
  vSelfOK, vValid, vParsed: Boolean;

  /// Whether the primary key made ASig, by its issuer subpackets.
  function IsSelf(const ASig: TPGPSig): Boolean;
  begin
    Result := (IsFingerprintSize(Length(ASig.IssuerFP)) and SameBytes(ASig.IssuerFP, vPrimary.FFingerprint)) or
      ((Length(ASig.IssuerID) = 8) and SameBytes(ASig.IssuerID, KeyIDOf(vPrimary.FFingerprint)));
  end;

  /// Whether ABody is a primary key binding signature (0x19) that ASub made over vPrefix.
  function BackSigned(ASub: TRALPGPKey; const ABody: TBytes): Boolean;
  begin
    Result := False;
    if Length(ABody) = 0 then
      Exit;
    try
      ParseSig(ABody, vBack);
    except
      Exit;
    end;
    Result := (vBack.SigType = $19) and SigChecks(ASub, vBack, vPrefix);
  end;

begin
  { RFC 4880 5.2.4 and 11.1: a self-signature counts only once it is verified
    over the data it covers; a user ID without a valid certification by the
    primary key, and a subkey without a valid binding, are dropped with their
    signatures, and a subkey signs only with a back signature it made }
  if (AFrom > ATo) or not (APackets[AFrom].Tag in [CTagSecKey, CTagPubKey]) then
    FailKey('no primary key');
  vPrimary := TRALPGPKey.Create;
  try
    vPrimary.Parse(APackets[AFrom].Body, False, APackets[AFrom].Tag = CTagSecKey);
  except
    vPrimary.Free;
    raise;
  end;
  AddKey(vPrimary);
  vSelfOK := False;
  vStart := AFrom;
  while vStart <= ATo do
  begin
    // a component: a packet and the signatures after it
    vEnd := vStart + 1;
    while (vEnd <= ATo) and (APackets[vEnd].Tag = CTagSig) do
      Inc(vEnd);
    vTag := APackets[vStart].Tag;
    vSub := nil;
    vValid := False;
    SetLength(vPrefix, 0);
    try
      if vStart = AFrom then
        vPrefix := KeyPrefix(vPrimary)
      else if vTag in [CTagUserID, CTagUAttr] then
      begin
        if vTag = CTagUserID then
          vMark := $B4
        else
          vMark := $D1;
        vPrefix := Cat(KeyPrefix(vPrimary), Cat(OneByte(vMark),
          Cat(BE32(Length(APackets[vStart].Body)), APackets[vStart].Body)));
      end
      else if vTag in [CTagPubSub, CTagSecSub] then
      begin
        // a subkey this unit cannot read is left out with its signatures
        vSub := TRALPGPKey.Create;
        try
          vSub.Parse(APackets[vStart].Body, True, vTag = CTagSecSub);
          vPrefix := Cat(KeyPrefix(vPrimary), KeyPrefix(vSub));
        except
          FreeAndNil(vSub);
        end;
      end;
      SetLength(vKeep, vEnd - vStart - 1);
      for vInt := vStart + 1 to vEnd - 1 do
      begin
        vIdx := vInt - vStart - 1;
        vKeep[vIdx] := True;
        vParsed := Length(vPrefix) > 0;
        if vParsed then
          try
            ParseSig(APackets[vInt].Body, vSig);
          except
            vParsed := False;
          end;
        // another key's signature, or one this unit cannot read, is carried as it is
        if not vParsed or not IsSelf(vSig) then
          Continue;
        case vSig.SigType of
          $10..$13:
            if vTag in [CTagUserID, CTagUAttr] then
            begin
              vKeep[vIdx] := SigChecks(vPrimary, vSig, vPrefix);
              if vKeep[vIdx] then
              begin
                vValid := True;
                ApplySig(vPrimary, vSig);
              end;
            end;
          $1F, $20:
            if vStart = AFrom then
            begin
              vKeep[vIdx] := SigChecks(vPrimary, vSig, vPrefix);
              if vKeep[vIdx] and (vSig.SigType = $20) then
                vPrimary.FRevoked := True
              else if vKeep[vIdx] then
              begin
                vSelfOK := True;
                ApplySig(vPrimary, vSig);
              end;
            end;
          $18, $28:
            if vSub <> nil then
            begin
              vKeep[vIdx] := SigChecks(vPrimary, vSig, vPrefix);
              if vKeep[vIdx] and (vSig.SigType = $28) then
                vSub.FRevoked := True
              else if vKeep[vIdx] then
              begin
                vValid := True;
                ApplySig(vSub, vSig);
                if BackSigned(vSub, vSig.Embedded) then
                  vSub.FSignOK := True;
              end;
            end;
        end;
      end;
      if (vStart = AFrom) or vValid then
      begin
        if vSub <> nil then
          AddKey(vSub)
        else if vStart <> AFrom then
        begin
          AddNode(vTag, APackets[vStart].Body);
          vSelfOK := True;
        end;
        vSub := nil;
        for vInt := vStart + 1 to vEnd - 1 do
          if vKeep[vInt - vStart - 1] then
            AddNode(CTagSig, APackets[vInt].Body);
      end;
    finally
      vSub.Free;
    end;
    vStart := vEnd;
  end;
  if not vSelfOK then
    FailKey('no valid self-signature');
end;

function TRALPGPCert.HasEmail(const AEmail: StringRAL): Boolean;
var
  vInt: IntegerRAL;
begin
  Result := False;
  for vInt := 0 to FUserIDs.Count - 1 do
    if LowerAscii(EmailOf(StringRAL(FUserIDs[vInt]))) = LowerAscii(RALTrim(AEmail)) then
    begin
      Result := True;
      Exit;
    end;
end;

function TRALPGPCert.MatchesID(const AID: StringRAL): Boolean;
var
  vText, vHexText: StringRAL;
  vInt, vJ, vK: IntegerRAL;
  vBytes: TBytes;
  vFP: StringRAL;
begin
  Result := False;
  vText := RALTrim(AID);
  if vText = '' then
    Exit;
  SetLength(vHexText, Length(vText));
  vK := 0;
  for vInt := 1 to Length(vText) do
    if vText[vInt] <> ' ' then
    begin
      Inc(vK);
      vHexText[vK] := vText[vInt];
    end;
  SetLength(vHexText, vK);
  if (Copy(vHexText, 1, 2) = '0x') or (Copy(vHexText, 1, 2) = '0X') then
    Delete(vHexText, 1, 2);
  if ((Length(vHexText) = 8) or (Length(vHexText) = 16) or (Length(vHexText) = 40)) and ParseHex(vHexText, vBytes) then
  begin
    for vInt := 1 to Length(vHexText) do
      if (vHexText[vInt] >= 'a') and (vHexText[vInt] <= 'f') then
        vHexText[vInt] := AnsiChar(Ord(vHexText[vInt]) - 32);
    for vInt := 0 to FKeys.Count - 1 do
    begin
      vFP := TRALPGPKey(FKeys[vInt]).GetFingerprint;
      if Copy(vFP, Length(vFP) - Length(vHexText) + 1, Length(vHexText)) = vHexText then
      begin
        Result := True;
        Exit;
      end;
    end;
    Exit;
  end;
  vText := LowerAscii(vText);
  for vJ := 0 to FUserIDs.Count - 1 do
    if RALMailPos(vText, LowerAscii(StringRAL(FUserIDs[vJ]))) > 0 then
    begin
      Result := True;
      Exit;
    end;
end;

procedure TRALPGPCert.Protect(const APassphrase: StringRAL);
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to FKeys.Count - 1 do
    if TRALPGPKey(FKeys[vInt]).FUnlocked then
      TRALPGPKey(FKeys[vInt]).Protect(APassphrase);
end;

function TRALPGPCert.PublicBytes: TBytes;
begin
  Result := PacketBytes(False);
end;

function TRALPGPCert.PublicText: StringRAL;
begin
  Result := RALPGPArmor(PacketBytes(False), 'PUBLIC KEY BLOCK', GetPrimary.FVersion <> 6);
end;

function TRALPGPCert.SecretBytes: TBytes;
begin
  if not GetHasSecret then
    raise ERALOpenPGP.Create(emPGPNoSecretKey);
  Result := PacketBytes(True);
end;

function TRALPGPCert.SecretText: StringRAL;
begin
  Result := RALPGPArmor(SecretBytes, 'PRIVATE KEY BLOCK', GetPrimary.FVersion <> 6);
end;

function TRALPGPCert.SigningKey: TRALPGPKey;
var
  vInt: IntegerRAL;
  vKey: TRALPGPKey;
  vNow: TDateTime;
begin
  Result := nil;
  vNow := RALNowUTC;
  if GetPrimary.FRevoked or GetPrimary.Expired(vNow) then
    Exit;
  for vInt := 0 to FKeys.Count - 1 do
  begin
    vKey := TRALPGPKey(FKeys[vInt]);
    if vKey.GetCanSign and vKey.GetHasSecret and not vKey.FRevoked and not vKey.Expired(vNow) then
    begin
      Result := vKey;
      Exit;
    end;
  end;
end;

procedure TRALPGPCert.Unlock(const APassphrase: StringRAL);
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to FKeys.Count - 1 do
    if TRALPGPKey(FKeys[vInt]).GetHasSecret then
      TRALPGPKey(FKeys[vInt]).Unlock(APassphrase);
end;

{ ---------------------------------------------------------------- generation }

/// A fresh certificate: primary key, user ID, self-signature, encryption subkey, binding.
function BuildGenerated(APrimary, ASub: TRALPGPKey; const AUserID, APassphrase: StringRAL): TRALPGPCert;
var
  vTime: Cardinal;
  vHashed: TBytes;
  vIdx: IntegerRAL;
begin
  vTime := UnixNow;
  Result := TRALPGPCert.Create;
  try
    APrimary.FFlags := $03;
    APrimary.FSignOK := True;
    ASub.FFlags := $0C;
    APrimary.FSigTime := vTime;
    ASub.FSigTime := vTime;
    Result.AddKey(APrimary);
    if APrimary.FVersion = 6 then
      { RFC 9580: a version 6 key carries its properties in a direct key signature,
        so a certificate without user IDs still says what the key does; the features say
        the keys read version 2 encrypted data, and the AEAD preference lists AES with OCB }
      Result.AddNode(CTagSig, BuildSig(APrimary, $1F,
        Cat(SubPacket(27, OneByte($03)), Cat(SubPacket(11, ConstBytes([CSymAES256, CSymAES128])),
        Cat(SubPacket(21, ConstBytes([CHashSHA512, CHashSHA256])), Cat(SubPacket(30, OneByte($09)),
        SubPacket(39, ConstBytes([CSymAES256, PGP_AEAD_OCB, CSymAES128, PGP_AEAD_OCB])))))),
        KeyPrefix(APrimary), vTime));
    Result.AddNode(CTagUserID, StrBytes(AUserID));
    vHashed := Cat(SubPacket(27, OneByte($03)), Cat(SubPacket(11, ConstBytes([CSymAES256, CSymAES192, CSymAES128])),
      Cat(SubPacket(21, ConstBytes([CHashSHA512, CHashSHA384, CHashSHA256, CHashSHA224, CHashSHA1])),
      Cat(SubPacket(22, ConstBytes([2, 1, 0])), Cat(SubPacket(30, OneByte(1)),
      Cat(SubPacket(23, OneByte($80)), SubPacket(25, OneByte(1))))))));
    Result.AddNode(CTagSig, BuildSig(APrimary, $13, vHashed,
      Cat(KeyPrefix(APrimary), UserIDPrefix(AUserID)), vTime));
    vIdx := Result.AddKey(ASub);
    ASub.FIsSub := True;
    if vIdx <> 1 then
      FailKey('subkey');
    Result.AddNode(CTagSig, BuildSig(APrimary, $18, SubPacket(27, OneByte($0C)),
      Cat(KeyPrefix(APrimary), KeyPrefix(ASub)), vTime));
    Result.Protect(APassphrase);
  except
    Result.Free;
    raise;
  end;
end;

/// Fills in the secret parts of a key from a freshly generated RSA key.
procedure GenerateRSAKey(AKey: TRALPGPKey; ABits: IntegerRAL);
var
  vGen: TRALRSAKey;
  vP, vQ: TRALBigNum;
begin
  vGen := TRALRSAKey.Generate(ABits);
  try
    vP := vGen.P;
    vQ := vGen.Q;
    if BigCompare(vP, vQ) > 0 then
    begin
      vP := vGen.Q;
      vQ := vGen.P;
    end;
    AKey.FAlgorithm := CAlgRSA;
    AKey.FN := BigToBytes(vGen.N);
    AKey.FE := BigToBytes(vGen.E);
    AKey.FD := BigToBytes(vGen.D);
    AKey.FP := BigToBytes(vP);
    AKey.FQ := BigToBytes(vQ);
    AKey.FU := BigToBytes(BigModInverse(vP, vQ));
  finally
    vGen.Free;
  end;
  AKey.FCreated := UnixNow;
  AKey.FFlags := -1;
  AKey.Compose;
  AKey.BuildRSA;
  AKey.FUnlocked := True;
end;

{ ---------------------------------------------------------------- TRALPGPKeyRing }

constructor TRALPGPKeyRing.Create;
begin
  inherited Create;
  FCerts := TList.Create;
end;

destructor TRALPGPKeyRing.Destroy;
begin
  Clear;
  FCerts.Free;
  inherited Destroy;
end;

procedure TRALPGPKeyRing.Clear;
var
  vInt: IntegerRAL;
begin
  for vInt := 0 to FCerts.Count - 1 do
    TObject(FCerts[vInt]).Free;
  FCerts.Clear;
end;

function TRALPGPKeyRing.Add(ACert: TRALPGPCert): Boolean;
var
  vInt: IntegerRAL;
  vOld: TRALPGPCert;
begin
  Result := True;
  for vInt := 0 to FCerts.Count - 1 do
  begin
    vOld := TRALPGPCert(FCerts[vInt]);
    if SameBytes(vOld.GetPrimary.FFingerprint, ACert.GetPrimary.FFingerprint) then
    begin
      if ACert.GetHasSecret and not vOld.GetHasSecret then
      begin
        FCerts[vInt] := ACert;
        vOld.Free;
      end
      else
      begin
        ACert.Free;
        Result := False;
      end;
      Exit;
    end;
  end;
  FCerts.Add(ACert);
end;

function TRALPGPKeyRing.Find(const AID: StringRAL): TRALPGPCert;
var
  vInt: IntegerRAL;
begin
  Result := nil;
  for vInt := 0 to FCerts.Count - 1 do
    if TRALPGPCert(FCerts[vInt]).MatchesID(AID) then
    begin
      Result := TRALPGPCert(FCerts[vInt]);
      Exit;
    end;
end;

function TRALPGPKeyRing.FindByEmail(const AEmail: StringRAL): TRALPGPCert;
var
  vInt: IntegerRAL;
begin
  Result := nil;
  for vInt := 0 to FCerts.Count - 1 do
    if TRALPGPCert(FCerts[vInt]).HasEmail(AEmail) then
    begin
      Result := TRALPGPCert(FCerts[vInt]);
      Exit;
    end;
end;

function TRALPGPKeyRing.FindByKeyID(const AKeyID: TBytes; out AKey: TRALPGPKey): TRALPGPCert;
var
  vInt: IntegerRAL;
begin
  Result := nil;
  AKey := nil;
  for vInt := 0 to FCerts.Count - 1 do
  begin
    AKey := TRALPGPCert(FCerts[vInt]).FindKey(AKeyID);
    if AKey <> nil then
    begin
      Result := TRALPGPCert(FCerts[vInt]);
      Exit;
    end;
  end;
end;

function TRALPGPKeyRing.GenerateEd25519(const AUserID: StringRAL;
  const APassphrase: StringRAL; APostQuantum: Boolean; AKeyVersion: TRALPGPKeyVersion): TRALPGPCert;
var
  vPrimary, vSub: TRALPGPKey;
  vPub, vPriv: TBytes;
begin
  vPrimary := TRALPGPKey.Create;
  vSub := TRALPGPKey.Create;
  try
    if AKeyVersion = pkv6 then
    begin
      vPrimary.FVersion := 6;
      vSub.FVersion := 6;
      if APostQuantum then
        vPrimary.FAlgorithm := CAlgMLDSA65Ed25519
      else
        vPrimary.FAlgorithm := CAlgEd25519;
    end
    else
      vPrimary.FAlgorithm := CAlgEdDSA;
    vPrimary.FSeed := RandomBytes(32);
    vPrimary.FPoint := RALEd25519PublicKey(vPrimary.FSeed);
    if vPrimary.FAlgorithm = CAlgMLDSA65Ed25519 then
    begin
      vPrimary.FKEMSeed := RandomBytes(32);
      RALMLDSAKeyGenInternal(mldsa65, vPrimary.FKEMSeed, vPub, vPriv);
      vPrimary.FKEMPublic := vPub;
    end;
    vPrimary.FCreated := UnixNow;
    vPrimary.FFlags := -1;
    vPrimary.Compose;
    vPrimary.FUnlocked := True;
    vSub.FIsSub := True;
    vSub.FSeed := RandomBytes(32);
    if APostQuantum then
    begin
      vSub.FAlgorithm := CAlgMLKEM768X25519;
      vSub.FPoint := RALX25519Base(vSub.FSeed);
      vSub.FKEMSeed := RandomBytes(64);
      vSub.FKEMPublic := KEMExpand(CAlgMLKEM768X25519, vSub.FKEMSeed).PubKey;
    end
    else if AKeyVersion = pkv6 then
    begin
      vSub.FAlgorithm := CAlgX25519;
      vSub.FPoint := RALX25519Base(vSub.FSeed);
    end
    else
    begin
      vSub.FAlgorithm := CAlgECDH;
      vSub.FSeed[0] := vSub.FSeed[0] and 248;
      vSub.FSeed[31] := (vSub.FSeed[31] and 127) or 64;
      vPub := RALX25519Base(vSub.FSeed);
      vSub.FPoint := vPub;
      vSub.FKDFHash := CHashSHA256;
      vSub.FKDFSym := CSymAES128;
    end;
    vSub.FCreated := vPrimary.FCreated;
    vSub.FFlags := -1;
    vSub.Compose;
    vSub.FUnlocked := True;
  except
    vPrimary.Free;
    vSub.Free;
    raise;
  end;
  Result := BuildGenerated(vPrimary, vSub, AUserID, APassphrase);
  FCerts.Add(Result);
end;

function TRALPGPKeyRing.GenerateEd448(const AUserID, APassphrase: StringRAL;
  APostQuantum: Boolean): TRALPGPCert;
var
  vPrimary, vSub: TRALPGPKey;
  vPub, vPriv: TBytes;
begin
  vPrimary := TRALPGPKey.Create;
  vSub := TRALPGPKey.Create;
  try
    vPrimary.FVersion := 6;
    vSub.FVersion := 6;
    if APostQuantum then
      vPrimary.FAlgorithm := CAlgMLDSA87Ed448
    else
      vPrimary.FAlgorithm := CAlgEd448;
    vPrimary.FSeed := RandomBytes(57);
    vPrimary.FPoint := RALEd448PublicKey(vPrimary.FSeed);
    if APostQuantum then
    begin
      vPrimary.FKEMSeed := RandomBytes(32);
      RALMLDSAKeyGenInternal(mldsa87, vPrimary.FKEMSeed, vPub, vPriv);
      vPrimary.FKEMPublic := vPub;
    end;
    vPrimary.FCreated := UnixNow;
    vPrimary.FFlags := -1;
    vPrimary.Compose;
    vPrimary.FUnlocked := True;
    vSub.FIsSub := True;
    vSub.FSeed := RandomBytes(56);
    vSub.FPoint := RALX448Base(vSub.FSeed);
    if APostQuantum then
    begin
      vSub.FAlgorithm := CAlgMLKEM1024X448;
      vSub.FKEMSeed := RandomBytes(64);
      vSub.FKEMPublic := KEMExpand(CAlgMLKEM1024X448, vSub.FKEMSeed).PubKey;
    end
    else
      vSub.FAlgorithm := CAlgX448;
    vSub.FCreated := vPrimary.FCreated;
    vSub.FFlags := -1;
    vSub.Compose;
    vSub.FUnlocked := True;
  except
    vPrimary.Free;
    vSub.Free;
    raise;
  end;
  Result := BuildGenerated(vPrimary, vSub, AUserID, APassphrase);
  FCerts.Add(Result);
end;

function TRALPGPKeyRing.GenerateSLHDSA(const AUserID, APassphrase: StringRAL;
  AAlgorithm: Byte): TRALPGPCert;
var
  vPrimary, vSub: TRALPGPKey;
  vPub, vPriv, vSeed: TBytes;
begin
  if not (AAlgorithm in [CAlgSLHDSA128s, CAlgSLHDSA128f, CAlgSLHDSA256s]) then
    FailUnsupported('SLH-DSA algorithm ' + StringRAL(IntToStr(AAlgorithm)));
  vPrimary := TRALPGPKey.Create;
  vSub := TRALPGPKey.Create;
  try
    vPrimary.FVersion := 6;
    vSub.FVersion := 6;
    vPrimary.FAlgorithm := AAlgorithm;
    RALSLHDSAGenerateKeyPair(SLHParamOf(AAlgorithm), vPub, vPriv, vSeed);
    vPrimary.FPoint := vPub;
    vPrimary.FSeed := vPriv;
    vPrimary.FCreated := UnixNow;
    vPrimary.FFlags := -1;
    vPrimary.Compose;
    vPrimary.FUnlocked := True;
    vSub.FIsSub := True;
    if AAlgorithm = CAlgSLHDSA256s then
    begin
      vSub.FAlgorithm := CAlgMLKEM1024X448;
      vSub.FSeed := RandomBytes(56);
      vSub.FPoint := RALX448Base(vSub.FSeed);
    end
    else
    begin
      vSub.FAlgorithm := CAlgMLKEM768X25519;
      vSub.FSeed := RandomBytes(32);
      vSub.FPoint := RALX25519Base(vSub.FSeed);
    end;
    vSub.FKEMSeed := RandomBytes(64);
    vSub.FKEMPublic := KEMExpand(vSub.FAlgorithm, vSub.FKEMSeed).PubKey;
    vSub.FCreated := vPrimary.FCreated;
    vSub.FFlags := -1;
    vSub.Compose;
    vSub.FUnlocked := True;
  except
    vPrimary.Free;
    vSub.Free;
    raise;
  end;
  Result := BuildGenerated(vPrimary, vSub, AUserID, APassphrase);
  FCerts.Add(Result);
end;

function TRALPGPKeyRing.GenerateRSA(const AUserID: StringRAL; ABits: IntegerRAL;
  const APassphrase: StringRAL): TRALPGPCert;
var
  vPrimary, vSub: TRALPGPKey;
begin
  vPrimary := TRALPGPKey.Create;
  vSub := TRALPGPKey.Create;
  try
    GenerateRSAKey(vPrimary, ABits);
    GenerateRSAKey(vSub, ABits);
    vSub.FIsSub := True;
  except
    vPrimary.Free;
    vSub.Free;
    raise;
  end;
  Result := BuildGenerated(vPrimary, vSub, AUserID, APassphrase);
  FCerts.Add(Result);
end;

function TRALPGPKeyRing.GetCount: IntegerRAL;
begin
  Result := FCerts.Count;
end;

function TRALPGPKeyRing.GetItem(AIndex: IntegerRAL): TRALPGPCert;
begin
  Result := TRALPGPCert(FCerts[AIndex]);
end;

function TRALPGPKeyRing.Import(const AText: StringRAL): IntegerRAL;
var
  vPos: IntegerRAL;
  vType: StringRAL;
  vData: TBytes;
begin
  Result := 0;
  vPos := 1;
  if RALMailPos('-----BEGIN PGP ', AText) = 0 then
  begin
    Result := ImportBytes(StrBytes(AText));
    Exit;
  end;
  while RALPGPDearmor(AText, vPos, vType, vData) do
    if (vType = 'PUBLIC KEY BLOCK') or (vType = 'PRIVATE KEY BLOCK') then
      Inc(Result, ImportBytes(vData));
end;

function TRALPGPKeyRing.ImportBytes(const AData: TBytes): IntegerRAL;
var
  vPackets: TRALPGPPackets;
  vInt, vStart, vCount: IntegerRAL;

  procedure Flush(AEnd: IntegerRAL);
  var
    vCert: TRALPGPCert;
  begin
    if vStart < 0 then
      Exit;
    vCert := TRALPGPCert.Create;
    try
      vCert.Load(vPackets, vStart, AEnd);
    except
      on ERALOpenPGP do
      begin
        vCert.Free;
        vCert := nil;
      end;
    end;
    if (vCert <> nil) and Add(vCert) then
      Inc(vCount);
  end;

begin
  vCount := 0;
  vPackets := RALPGPReadPackets(AData);
  vStart := -1;
  for vInt := 0 to High(vPackets) do
    if vPackets[vInt].Tag in [CTagSecKey, CTagPubKey] then
    begin
      Flush(vInt - 1);
      vStart := vInt;
    end;
  Flush(High(vPackets));
  Result := vCount;
end;

function TRALPGPKeyRing.ImportFile(const AFileName: string): IntegerRAL;
begin
  Result := Import(RALBytesToString(RALReadFileBytes(AFileName)));
end;

procedure TRALPGPKeyRing.Remove(ACert: TRALPGPCert);
var
  vInt: IntegerRAL;
begin
  vInt := FCerts.IndexOf(ACert);
  if vInt >= 0 then
  begin
    FCerts.Delete(vInt);
    ACert.Free;
  end;
end;

{ ---------------------------------------------------------------- MIME helpers }

/// Line breaks of the bytes as CRLF only, the form that is signed.
function ToCRLF(const AData: TBytes): TBytes;
var
  vInt, vOut: IntegerRAL;
begin
  Result := nil;
  SetLength(Result, Length(AData) * 2);
  vOut := 0;
  for vInt := 0 to High(AData) do
  begin
    if (AData[vInt] = 10) and ((vInt = 0) or (AData[vInt - 1] <> 13)) then
    begin
      Result[vOut] := 13;
      Inc(vOut);
    end;
    Result[vOut] := AData[vInt];
    Inc(vOut);
  end;
  SetLength(Result, vOut);
end;

/// Base64 of the bytes in lines of 76 characters, each ending in CRLF.
function Base64Lines(const AData: TBytes): StringRAL;
var
  vText: StringRAL;
  vPos: IntegerRAL;
begin
  vText := TRALBase64.Encode(AData);
  Result := '';
  vPos := 1;
  while vPos <= Length(vText) do
  begin
    Result := Result + Copy(vText, vPos, 76) + CCRLF;
    Inc(vPos, 76);
  end;
end;

/// The bytes of a base64 text that may have line breaks and blanks.
function Base64Bytes(const AData: TBytes): TBytes;
var
  vText: StringRAL;
  vInt, vOut: IntegerRAL;
  vClean: TBytes;
begin
  Result := nil;
  SetLength(vClean, Length(AData));
  vOut := 0;
  for vInt := 0 to High(AData) do
    if not (AData[vInt] in [9, 10, 13, 32]) then
    begin
      vClean[vOut] := AData[vInt];
      Inc(vOut);
    end;
  SetLength(vClean, vOut);
  if vOut = 0 then
  begin
    SetLength(Result, 0);
    Exit;
  end;
  vText := RALBytesToString(vClean);
  Result := TRALBase64.DecodeAsBytes(vText);
end;

/// Splits a message into open headers, content headers and body.
procedure SplitMessage(const AData: TBytes; out ASplit: TMsgSplit);
var
  vOuter, vEntity: TMemoryStream;
  vPos, vLen, vEnd, vCe, vBodyStart: IntegerRAL;
  vField: StringRAL;
  vInHeader: Boolean;

  procedure Flush;
  var
    vName: StringRAL;
    vColon: IntegerRAL;
    vUnfolded: StringRAL;
    vInt: IntegerRAL;
  begin
    if vField = '' then
      Exit;
    vColon := RALMailPos(':', vField);
    if vColon > 1 then
      vName := LowerAscii(Copy(vField, 1, vColon - 1))
    else
      vName := '';
    if Copy(vName, 1, 8) = 'content-' then
    begin
      PutStr(vEntity, vField + CCRLF);
      if vName = 'content-type' then
      begin
        vUnfolded := '';
        for vInt := vColon + 1 to Length(vField) do
          if not (vField[vInt] in [CCR, CLF]) then
            vUnfolded := vUnfolded + Copy(vField, vInt, 1);
        ASplit.ContentType := vUnfolded;
      end;
    end
    else
      PutStr(vOuter, vField + CCRLF);
    vField := '';
  end;

begin
  ASplit.ContentType := '';
  vOuter := TMemoryStream.Create;
  vEntity := TMemoryStream.Create;
  try
    vLen := Length(AData);
    vPos := 0;
    vBodyStart := vLen;
    vField := '';
    vInHeader := True;
    while vInHeader and (vPos < vLen) do
    begin
      vEnd := vPos;
      while (vEnd < vLen) and (AData[vEnd] <> 10) do
        Inc(vEnd);
      vCe := vEnd;
      if (vCe > vPos) and (AData[vCe - 1] = 13) then
        Dec(vCe);
      if vCe = vPos then
      begin
        Flush;
        vBodyStart := vEnd + 1;
        if vBodyStart > vLen then
          vBodyStart := vLen;
        vInHeader := False;
      end
      else
      begin
        if (AData[vPos] in [9, 32]) and (vField <> '') then
          vField := vField + CCRLF + RALBytesToString(Slice(AData, vPos, vCe - vPos))
        else
        begin
          Flush;
          vField := RALBytesToString(Slice(AData, vPos, vCe - vPos));
        end;
        vPos := vEnd + 1;
      end;
    end;
    Flush;
    ASplit.Outer := StreamBytes(vOuter);
    ASplit.Entity := StreamBytes(vEntity);
    ASplit.Body := Slice(AData, vBodyStart, vLen - vBodyStart);
  finally
    vOuter.Free;
    vEntity.Free;
  end;
end;

/// Whether the open headers hold a MIME-Version.
function HasMimeVersion(const AOuter: TBytes): Boolean;
begin
  Result := RALMailPos('mime-version:', LowerAscii(RALBytesToString(AOuter))) > 0;
end;

/// The open headers with the line of a header removed.
function DropHeader(const AOuter: TBytes; const AName: StringRAL): TBytes;
var
  vText, vLine: StringRAL;
  vOut: TMemoryStream;
  vPos, vEnd: IntegerRAL;
  vSkip: Boolean;
begin
  vText := RALBytesToString(AOuter);
  vOut := TMemoryStream.Create;
  try
    vPos := 1;
    vSkip := False;
    while vPos <= Length(vText) do
    begin
      vEnd := vPos;
      while (vEnd <= Length(vText)) and (vText[vEnd] <> CLF) do
        Inc(vEnd);
      vLine := Copy(vText, vPos, vEnd - vPos + 1);
      if (vLine <> '') and (vLine[1] in [' ', #9]) then
      begin
        { a continuation follows its field }
      end
      else
        vSkip := Copy(LowerAscii(vLine), 1, Length(AName) + 1) = LowerAscii(AName) + ':';
      if not vSkip then
        PutStr(vOut, vLine);
      vPos := vEnd + 1;
    end;
    Result := StreamBytes(vOut);
  finally
    vOut.Free;
  end;
end;

/// A boundary that does not occur in the body.
function NewBoundary: StringRAL;
var
  vRnd: TBytes;
  vInt: IntegerRAL;
begin
  vRnd := RandomBytes(12);
  Result := '=_RALPGP_';
  for vInt := 0 to High(vRnd) do
    Result := Result + StringRAL(Chr(Ord('a') + (vRnd[vInt] mod 26)));
end;

/// The position (from 0) where ASub starts in AData from AFrom; -1 when absent.
function FindBytes(const AData: TBytes; const ASub: TBytes; AFrom: IntegerRAL): IntegerRAL;
var
  vInt, vJ: IntegerRAL;
begin
  Result := -1;
  for vInt := AFrom to Length(AData) - Length(ASub) do
    if AData[vInt] = ASub[0] then
    begin
      vJ := 1;
      while (vJ < Length(ASub)) and (AData[vInt + vJ] = ASub[vJ]) do
        Inc(vJ);
      if vJ = Length(ASub) then
      begin
        Result := vInt;
        Exit;
      end;
    end;
end;

/// The next boundary line from AFrom: its start, where its line ends, whether it closes.
function NextDelimiter(const ABody, ADelim: TBytes; AFrom: IntegerRAL; out AStart, ALineEnd: IntegerRAL;
  out AClose: Boolean): Boolean;
var
  vPos, vAfter: IntegerRAL;
begin
  Result := False;
  vPos := AFrom;
  while True do
  begin
    vPos := FindBytes(ABody, ADelim, vPos);
    if vPos < 0 then
      Exit;
    if (vPos = 0) or (ABody[vPos - 1] = 10) then
    begin
      vAfter := vPos + Length(ADelim);
      AClose := (vAfter + 1 < Length(ABody)) and (ABody[vAfter] = Ord('-')) and
        (ABody[vAfter + 1] = Ord('-'));
      if (vAfter >= Length(ABody)) or AClose or (ABody[vAfter] in [9, 10, 13, 32]) then
      begin
        AStart := vPos;
        ALineEnd := vAfter;
        while (ALineEnd < Length(ABody)) and (ABody[ALineEnd] <> 10) do
          Inc(ALineEnd);
        Inc(ALineEnd);
        if ALineEnd > Length(ABody) then
          ALineEnd := Length(ABody);
        Result := True;
        Exit;
      end;
    end;
    Inc(vPos);
  end;
end;

/// A part's bytes between two positions, without the line break of the delimiter.
function PartBytes(const ABody: TBytes; AStart, AEnd: IntegerRAL): TBytes;
begin
  if (AEnd > AStart) and (ABody[AEnd - 1] = 10) then
    Dec(AEnd);
  if (AEnd > AStart) and (ABody[AEnd - 1] = 13) then
    Dec(AEnd);
  Result := Slice(ABody, AStart, AEnd - AStart);
end;

/// The two parts of a multipart/signed body.
function SignedParts(const ABody: TBytes; const ABoundary: StringRAL;
  out AContent, ASignature: TBytes): Boolean;
var
  vDelim: TBytes;
  vStart1, vLine1, vStart2, vLine2, vStart3, vLine3: IntegerRAL;
  vClose: Boolean;
begin
  Result := False;
  vDelim := StrBytes('--' + ABoundary);
  if not NextDelimiter(ABody, vDelim, 0, vStart1, vLine1, vClose) or vClose then
    Exit;
  if not NextDelimiter(ABody, vDelim, vLine1, vStart2, vLine2, vClose) or vClose then
    Exit;
  AContent := PartBytes(ABody, vLine1, vStart2);
  if NextDelimiter(ABody, vDelim, vLine2, vStart3, vLine3, vClose) then
    ASignature := PartBytes(ABody, vLine2, vStart3)
  else
    ASignature := PartBytes(ABody, vLine2, Length(ABody));
  Result := True;
end;

/// The open headers followed by an entity (content headers, empty line, body).
function Assemble(const AOuter, AEntity: TBytes): TBytes;
var
  vInner: TMsgSplit;
  vOuter: TBytes;
begin
  SplitMessage(AEntity, vInner);
  vOuter := AOuter;
  if HasMimeVersion(vInner.Outer) then
    vOuter := DropHeader(vOuter, 'MIME-Version');
  Result := Cat(Cat(Cat(vOuter, vInner.Outer), vInner.Entity), StrBytes(CCRLF));
  Result := Cat(Result, vInner.Body);
end;

/// The text of a content type header, to read parameters.
function CTMain(const AValue: StringRAL): StringRAL;
begin
  Result := RALMailHeaderMain(AValue);
end;


{ ---------------------------------------------------------------- messages }

/// The info record with nothing found.
procedure ResetInfo(var AInfo: TRALPGPInfo);
begin
  AInfo.ContentCipher := '';
  AInfo.Encrypted := False;
  AInfo.Error := '';
  AInfo.HashAlgorithm := '';
  AInfo.KeyExpired := False;
  AInfo.KeyRevoked := False;
  AInfo.Signed := False;
  AInfo.SignatureValid := False;
  AInfo.SignerEmail := '';
  AInfo.SignerFingerprint := '';
  AInfo.SignerKeyID := '';
  AInfo.SignerKnown := False;
  AInfo.SignerUserID := '';
  AInfo.SigningTime := 0;
  AInfo.Valid := False;
end;

/// The bytes of an armored or binary OpenPGP object: the first armor block, or the data.
function UnwrapArmor(const AData: TBytes): TBytes;
var
  vText, vType: StringRAL;
  vPos: IntegerRAL;
begin
  if (Length(AData) > 0) and ((AData[0] and $80) = 0) then
  begin
    vText := RALBytesToString(AData);
    vPos := 1;
    if not RALPGPDearmor(vText, vPos, vType, Result) then
      FailArmor('no armor block');
  end
  else
    Result := AData;
end;

/// A literal data packet holding AData.
function LiteralPacket(const AData: TBytes): TBytes;
begin
  Result := RALPGPWritePacket(CTagLiteral, Cat(ConstBytes([Ord('b'), 0]), Cat(BE32(UnixNow), AData)));
end;

/// The session key block: algorithm, key, checksum.
function SessionBlock(ASym: Byte; const AKey: TBytes): TBytes;
begin
  Result := Cat(OneByte(ASym), Cat(AKey, BE16(Checksum16(AKey))));
end;

/// The key encryption key of an ECDH message (RFC 6637 7).
function ECDHKek(AKey: TRALPGPKey; const AShared: TBytes): TBytes;
var
  vParam, vHash: TBytes;
  vSize: IntegerRAL;
begin
  vParam := Cat(OneByte(Length(COIDCurve25519)), Cat(ConstBytes(COIDCurve25519),
    Cat(OneByte(CAlgECDH), Cat(ConstBytes([3, 1, AKey.FKDFHash, AKey.FKDFSym]),
    Cat(StrBytes(CAnonymousSender), AKey.FFingerprint)))));
  vHash := HashBytes(AKey.FKDFHash, Cat(BE32(1), Cat(AShared, vParam)));
  vSize := SymKeySize(AKey.FKDFSym);
  if (vSize = 0) or (vSize > Length(vHash)) then
    FailUnsupported('ECDH key derivation');
  Result := Slice(vHash, 0, vSize);
end;

/// All octets are zero (a low order point gives this shared secret).
function IsAllZero(const A: TBytes): Boolean;
var
  vInt: IntegerRAL;
begin
  Result := True;
  for vInt := 0 to High(A) do
    if A[vInt] <> 0 then
      Result := False;
end;

/// The key encryption key of a native X25519 or X448 message (RFC 9580 5.1.6, 5.1.7).
function NativeKEK(AAlg: Byte; const AEph, APub, AShared: TBytes): TBytes;
var
  vNoSalt: TBytes;
begin
  SetLength(vNoSalt, 0);
  if AAlg = CAlgX25519 then
    Result := RALHKDFDerive(rhkSHA256, Cat(AEph, Cat(APub, AShared)), vNoSalt,
      StrBytes('OpenPGP X25519'), 16)
  else
    Result := RALHKDFDerive(rhkSHA512, Cat(AEph, Cat(APub, AShared)), vNoSalt,
      StrBytes('OpenPGP X448'), 32);
end;

/// The AEAD algorithm id of a mode.
function AEADIdOf(AMode: TRALPGPAEADMode): Byte;
begin
  case AMode of
    pgaEAX: Result := PGP_AEAD_EAX;
    pgaGCM: Result := PGP_AEAD_GCM;
  else
    Result := PGP_AEAD_OCB;
  end;
end;

/// The public-key encrypted session key packet of a key: version 3, or 6 with AV6.
function PKESKPacket(AKey: TRALPGPKey; ASym: Byte; const ASessionKey: TBytes;
  AV6: Boolean = False): TBytes;
var
  vM, vEph, vEphPub, vShared, vKek, vPadded, vWrapped, vHead, vKemShare, vKemCT: TBytes;
  vPad, vInt: IntegerRAL;
begin
  if AV6 then
  begin
    vM := Cat(ASessionKey, BE16(Checksum16(ASessionKey)));
    vHead := Cat(ConstBytes([6, 1 + Length(AKey.FFingerprint), AKey.FVersion]),
      Cat(AKey.FFingerprint, OneByte(AKey.FAlgorithm)));
  end
  else
  begin
    vM := SessionBlock(ASym, ASessionKey);
    vHead := Cat(OneByte(3), Cat(KeyIDOf(AKey.FFingerprint), OneByte(AKey.FAlgorithm)));
  end;
  if AKey.FAlgorithm in [CAlgRSA, CAlgRSAEnc] then
    Result := Cat(vHead, MPIWrite(RALRSAPKCS1Encrypt(AKey.FRSA, vM)))
  else if AKey.FAlgorithm = CAlgECDH then
  begin
    vEph := RandomBytes(32);
    vEphPub := RALX25519Base(vEph);
    vShared := RALX25519(vEph, AKey.FPoint);
    vKek := ECDHKek(AKey, vShared);
    vPad := 8 - (Length(vM) mod 8);
    vPadded := Cat(vM, vM);
    SetLength(vPadded, Length(vM) + vPad);
    for vInt := Length(vM) to High(vPadded) do
      vPadded[vInt] := vPad;
    vWrapped := AESKeyWrap(vKek, vPadded);
    Result := Cat(vHead, Cat(MPIWrite(Cat(OneByte($40), vEphPub)), Cat(OneByte(Length(vWrapped)), vWrapped)));
  end
  else if AKey.FAlgorithm in [CAlgX25519, CAlgX448] then
  begin
    if AKey.FAlgorithm = CAlgX25519 then
    begin
      vEph := RandomBytes(32);
      vEphPub := RALX25519Base(vEph);
      vShared := RALX25519(vEph, AKey.FPoint);
    end
    else
    begin
      vEph := RandomBytes(56);
      vEphPub := RALX448Base(vEph);
      vShared := RALX448(vEph, AKey.FPoint);
    end;
    vKek := NativeKEK(AKey.FAlgorithm, vEphPub, AKey.FPoint, vShared);
    vWrapped := AESKeyWrap(vKek, ASessionKey);
    if AV6 then
      Result := Cat(vHead, Cat(vEphPub, Cat(OneByte(Length(vWrapped)), vWrapped)))
    else
      Result := Cat(vHead, Cat(vEphPub, Cat(OneByte(Length(vWrapped) + 1),
        Cat(OneByte(ASym), vWrapped))));
  end
  else if IsPQKEMAlg(AKey.FAlgorithm) then
  begin
    if AKey.FAlgorithm = CAlgMLKEM1024X448 then
    begin
      vEph := RandomBytes(56);
      vEphPub := RALX448Base(vEph);
      vShared := RALX448(vEph, AKey.FPoint);
    end
    else
    begin
      vEph := RandomBytes(32);
      vEphPub := RALX25519Base(vEph);
      vShared := RALX25519(vEph, AKey.FPoint);
    end;
    RALMLKEMEncaps(MLKEMParamOf(AKey.FAlgorithm), AKey.FKEMPublic, vKemShare, vKemCT);
    vKek := CompositeKEK(AKey.FAlgorithm, vKemShare, vShared, vEphPub, AKey.FPoint);
    vWrapped := AESKeyWrap(vKek, ASessionKey);
    if AV6 then
      Result := Cat(vHead, Cat(vEphPub, Cat(vKemCT, Cat(OneByte(Length(vWrapped)), vWrapped))))
    else
      Result := Cat(vHead, Cat(vEphPub, Cat(vKemCT, Cat(OneByte(Length(vWrapped) + 1),
        Cat(OneByte(ASym), vWrapped)))));
  end
  else
    FailUnsupported('encryption with algorithm ' + StringRAL(IntToStr(AKey.FAlgorithm)));
  Result := RALPGPWritePacket(CTagPKESK, Result);
end;

/// Recovers the session key of a native X25519 or X448 PKESK whose material starts at APos.
function UnwrapNative(AKey: TRALPGPKey; const ABody: TBytes; APos: IntegerRAL; AV6: Boolean;
  out ASym: Byte; out ASessionKey: TBytes): Boolean;
var
  vSize, vLen: IntegerRAL;
  vEph, vShared, vWrapped: TBytes;
begin
  Result := False;
  SetLength(ASessionKey, 0);
  ASym := 0;
  if AKey.FAlgorithm = CAlgX25519 then
    vSize := 32
  else
    vSize := 56;
  if APos + vSize + 1 > Length(ABody) then
    Exit;
  vEph := Slice(ABody, APos, vSize);
  Inc(APos, vSize);
  vLen := ABody[APos];
  Inc(APos);
  if APos + vLen <> Length(ABody) then
    Exit;
  if not AV6 then
  begin
    if vLen < 2 then
      Exit;
    ASym := ABody[APos];
    Inc(APos);
    Dec(vLen);
  end;
  vWrapped := Slice(ABody, APos, vLen);
  if AKey.FAlgorithm = CAlgX25519 then
    vShared := RALX25519(AKey.FSeed, vEph)
  else
    vShared := RALX448(AKey.FSeed, vEph);
  if IsAllZero(vShared) then
    Exit;
  if not AESKeyUnwrap(NativeKEK(AKey.FAlgorithm, vEph, AKey.FPoint, vShared), vWrapped,
    ASessionKey) then
    Exit;
  if AV6 then
    Result := IsAESKeySize(Length(ASessionKey))
  else
    Result := SymKeySize(ASym) = Length(ASessionKey);
end;

/// Reads an S2K specifier (types 0, 1, 3 and 4) at APos and derives AKeyLen octets from it.
function S2KFromSpec(const ABody: TBytes; var APos: IntegerRAL; const APass: TBytes;
  AKeyLen: IntegerRAL; out AKey: TBytes): Boolean;
var
  vSalt: TBytes;
  vArgon: TRALPGPArgon2;
begin
  Result := False;
  SetLength(AKey, 0);
  SetLength(vSalt, 0);
  if APos >= Length(ABody) then
    Exit;
  case ABody[APos] of
    0:
      begin
        if APos + 2 > Length(ABody) then
          Exit;
        AKey := S2KDerive(ABody[APos + 1], 0, vSalt, 0, APass, AKeyLen);
        Inc(APos, 2);
      end;
    1:
      begin
        if APos + 10 > Length(ABody) then
          Exit;
        AKey := S2KDerive(ABody[APos + 1], 1, Slice(ABody, APos + 2, 8), 0, APass, AKeyLen);
        Inc(APos, 10);
      end;
    3:
      begin
        if APos + 11 > Length(ABody) then
          Exit;
        AKey := S2KDerive(ABody[APos + 1], 3, Slice(ABody, APos + 2, 8), ABody[APos + 10],
          APass, AKeyLen);
        Inc(APos, 11);
      end;
    4:
      begin
        if APos + 20 > Length(ABody) then
          Exit;
        vArgon.Salt := Slice(ABody, APos + 1, 16);
        vArgon.Passes := ABody[APos + 17];
        vArgon.Parallelism := ABody[APos + 18];
        vArgon.MemoryExp := ABody[APos + 19];
        { a message may ask for any cost: keep what RFC 9580 recommends and a little more }
        if (vArgon.Passes < 1) or (vArgon.Passes > 16) or (vArgon.Parallelism < 1) or
          (vArgon.MemoryExp > PGP_ARGON2_MAX_MEMORY_EXP) then
          Exit;
        AKey := RALPGPS2KArgon2(vArgon, APass, AKeyLen);
        Inc(APos, 20);
      end;
  else
    Exit;
  end;
  Result := True;
end;

/// Recovers the session key of a SKESK (version 4 or 6) with the password.
function UnwrapSKESK(const ABody, APass: TBytes; out ASym: Byte;
  out ASessionKey: TBytes): Boolean;
var
  vPos, vKeyLen, vNonceLen, vS2KLen, vEnd: IntegerRAL;
  vKey, vData, vIV: TBytes;
  vAEAD: Byte;
begin
  Result := False;
  SetLength(ASessionKey, 0);
  ASym := 0;
  if Length(ABody) < 4 then
    Exit;
  if ABody[0] = 4 then
  begin
    ASym := ABody[1];
    vKeyLen := SymKeySize(ASym);
    if vKeyLen = 0 then
      Exit;
    vPos := 2;
    if not S2KFromSpec(ABody, vPos, APass, vKeyLen, vKey) then
      Exit;
    if vPos = Length(ABody) then
      ASessionKey := vKey
    else
    begin
      vData := Slice(ABody, vPos, Length(ABody) - vPos);
      CFBCrypt(vKey, ZeroIV, vData, False);
      if Length(vData) < 2 then
        Exit;
      ASym := vData[0];
      ASessionKey := Slice(vData, 1, Length(vData) - 1);
    end;
    Result := SymKeySize(ASym) = Length(ASessionKey);
  end
  else if ABody[0] = 6 then
  begin
    ASym := ABody[2];
    vAEAD := ABody[3];
    vS2KLen := ABody[4];
    vKeyLen := SymKeySize(ASym);
    vNonceLen := RALPGPAEADNonceSize(vAEAD);
    if (vKeyLen = 0) or (vNonceLen = 0) or (ABody[1] <> 3 + vS2KLen + vNonceLen) then
      Exit;
    vEnd := 5 + vS2KLen;
    if vEnd + vNonceLen + 16 > Length(ABody) then
      Exit;
    vPos := 5;
    if not S2KFromSpec(ABody, vPos, APass, vKeyLen, vKey) or (vPos <> vEnd) then
      Exit;
    vIV := Slice(ABody, vEnd, vNonceLen);
    vData := Slice(ABody, vEnd + vNonceLen, Length(ABody) - vEnd - vNonceLen);
    vKey := RALPGPKeyKEK(vKey, CTagSKESK, 6, ASym, vAEAD);
    if not RALPGPAEADOpen(vAEAD, vKey, vIV, ConstBytes([$C3, 6, ASym, vAEAD]), vData,
      ASessionKey) then
      Exit;
    Result := IsAESKeySize(Length(ASessionKey));
  end;
end;

/// The SKESK packet that gives the session key to whoever knows the password.
function SKESKPacket(const APass: TBytes; ASym, AAEAD: Byte; const ASessionKey: TBytes;
  AV6: Boolean): TBytes;
var
  vSalt, vKey, vS2K, vData, vIV: TBytes;
  vArgon: TRALPGPArgon2;
begin
  if AV6 then
  begin
    { RFC 9106's second recommendation, as for a protected key: 3 passes, 4 lanes, 64 MiB }
    vArgon.Salt := RandomBytes(16);
    vArgon.Passes := 3;
    vArgon.Parallelism := 4;
    vArgon.MemoryExp := 16;
    vS2K := Cat(OneByte(4), Cat(vArgon.Salt, ConstBytes([vArgon.Passes, vArgon.Parallelism,
      vArgon.MemoryExp])));
    vKey := RALPGPKeyKEK(RALPGPS2KArgon2(vArgon, APass, SymKeySize(ASym)), CTagSKESK, 6, ASym,
      AAEAD);
    vIV := RandomBytes(RALPGPAEADNonceSize(AAEAD));
    vData := RALPGPAEADSeal(AAEAD, vKey, vIV, ConstBytes([$C3, 6, ASym, AAEAD]), ASessionKey);
    Result := Cat(ConstBytes([6, 3 + Length(vS2K) + Length(vIV), ASym, AAEAD, Length(vS2K)]),
      Cat(vS2K, Cat(vIV, vData)));
  end
  else
  begin
    vSalt := RandomBytes(8);
    vKey := S2KDerive(CHashSHA256, 3, vSalt, CS2KCountByte, APass, SymKeySize(ASym));
    vData := Cat(OneByte(ASym), ASessionKey);
    CFBCrypt(vKey, ZeroIV, vData, True);
    Result := Cat(ConstBytes([4, ASym, 3, CHashSHA256]), Cat(vSalt, Cat(OneByte(CS2KCountByte), vData)));
  end;
  Result := RALPGPWritePacket(CTagSKESK, Result);
end;

/// Recovers the session key of a PKESK for an ML-KEM + ECDH key (RFC 9980 4.2.4); APos is where the material starts.
function UnwrapComposite(AKey: TRALPGPKey; const ABody: TBytes; APos: IntegerRAL; AV6: Boolean;
  out ASym: Byte; out ASessionKey: TBytes): Boolean;
var
  vLen, vCurve, vCipher: IntegerRAL;
  vECDHCT, vKemCT, vWrapped, vShared, vKemShare, vKek: TBytes;
begin
  Result := False;
  SetLength(ASessionKey, 0);
  ASym := 0;
  vCurve := CurveSizeOf(AKey.FAlgorithm);
  vCipher := RALMLKEMCipherSize(MLKEMParamOf(AKey.FAlgorithm));
  if APos + vCurve + vCipher + 2 > Length(ABody) then
    Exit;
  vECDHCT := Slice(ABody, APos, vCurve);
  vKemCT := Slice(ABody, APos + vCurve, vCipher);
  APos := APos + vCurve + vCipher;
  vLen := ABody[APos];
  Inc(APos);
  if APos + vLen <> Length(ABody) then
    Exit;
  if not AV6 then
  begin
    if vLen < 2 then
      Exit;
    ASym := ABody[APos];
    Inc(APos);
    Dec(vLen);
    if not (ASym in [CSymAES128, CSymAES192, CSymAES256]) then
      Exit;
  end;
  vWrapped := Slice(ABody, APos, vLen);
  if AKey.FAlgorithm = CAlgMLKEM1024X448 then
    vShared := RALX448(AKey.FSeed, vECDHCT)
  else
    vShared := RALX25519(AKey.FSeed, vECDHCT);
  if IsAllZero(vShared) then
    Exit;
  vKemShare := RALMLKEMDecaps(MLKEMParamOf(AKey.FAlgorithm),
    KEMExpand(AKey.FAlgorithm, AKey.FKEMSeed).SecKey, vKemCT);
  vKek := CompositeKEK(AKey.FAlgorithm, vKemShare, vShared, vECDHCT, AKey.FPoint);
  if not AESKeyUnwrap(vKek, vWrapped, ASessionKey) then
    Exit;
  if AV6 then
    Result := IsAESKeySize(Length(ASessionKey))
  else
    Result := SymKeySize(ASym) = Length(ASessionKey);
end;

/// Recovers the session key of a PKESK body with an unlocked secret key; False if no fit.
function UnwrapSession(AKey: TRALPGPKey; const ABody: TBytes; out ASym: Byte;
  out ASessionKey: TBytes): Boolean;
var
  vPos, vLen, vPad, vInt: IntegerRAL;
  vC, vM, vV, vWrapped, vPadded, vShared: TBytes;
  vAllZero, vV6: Boolean;
begin
  Result := False;
  SetLength(ASessionKey, 0);
  ASym := 0;
  if Length(ABody) < 11 then
    Exit;
  vV6 := ABody[0] = 6;
  if vV6 then
  begin
    vPos := 2 + ABody[1];
    if (vPos >= Length(ABody)) or not ((ABody[vPos] = AKey.FAlgorithm) or
      ((ABody[vPos] in [CAlgRSA, CAlgRSAEnc]) and (AKey.FAlgorithm in [CAlgRSA, CAlgRSAEnc]))) then
      Exit;
    Inc(vPos);
  end
  else if ABody[0] = 3 then
    vPos := 10
  else
    Exit;
  if AKey.FAlgorithm in [CAlgX25519, CAlgX448] then
  begin
    Result := UnwrapNative(AKey, ABody, vPos, vV6, ASym, ASessionKey);
    Exit;
  end;
  if AKey.FAlgorithm in [CAlgRSA, CAlgRSAEnc] then
  begin
    vC := MPIRead(ABody, vPos);
    if not RALRSAPKCS1Decrypt(AKey.FRSA, PadLeft(vC, (AKey.FRSA.Bits + 7) div 8), vM) then
      Exit;
  end
  else if AKey.FAlgorithm = CAlgECDH then
  begin
    vV := MPIRead(ABody, vPos);
    if (Length(vV) <> 33) or (vV[0] <> $40) or (vPos >= Length(ABody)) then
      Exit;
    vLen := ABody[vPos];
    Inc(vPos);
    if vPos + vLen > Length(ABody) then
      Exit;
    vWrapped := Slice(ABody, vPos, vLen);
    vShared := RALX25519(AKey.FSeed, Slice(vV, 1, 32));
    vAllZero := True;
    for vInt := 0 to High(vShared) do
      if vShared[vInt] <> 0 then
        vAllZero := False;
    if vAllZero then
      Exit;
    if not AESKeyUnwrap(ECDHKek(AKey, vShared), vWrapped, vPadded) then
      Exit;
    vPad := vPadded[High(vPadded)];
    if (vPad < 1) or (vPad > 8) or (vPad >= Length(vPadded)) then
      Exit;
    for vInt := Length(vPadded) - vPad to High(vPadded) do
      if vPadded[vInt] <> vPad then
        Exit;
    vM := Slice(vPadded, 0, Length(vPadded) - vPad);
  end
  else if IsPQKEMAlg(AKey.FAlgorithm) then
  begin
    Result := UnwrapComposite(AKey, ABody, vPos, vV6, ASym, ASessionKey);
    Exit;
  end
  else
    Exit;
  if vV6 then
  begin
    if Length(vM) < 18 then
      Exit;
    ASessionKey := Slice(vM, 0, Length(vM) - 2);
    Result := (IsAESKeySize(Length(ASessionKey))) and
      (Checksum16(ASessionKey) = RdBE16(vM, Length(vM) - 2));
    Exit;
  end;
  if Length(vM) < 4 then
    Exit;
  ASym := vM[0];
  ASessionKey := Slice(vM, 1, Length(vM) - 3);
  Result := (SymKeySize(ASym) = Length(ASessionKey)) and
    (Checksum16(ASessionKey) = RdBE16(vM, Length(vM) - 2));
end;

/// The SEIPD packet (version 1) that encrypts the packets in APlain.
function BuildSEIPD(const APlain: TBytes; ASym: Byte; const AKey: TBytes): TBytes;
var
  vPrefix, vData: TBytes;
begin
  vPrefix := RandomBytes(16);
  vPrefix := Cat(vPrefix, Slice(vPrefix, 14, 2));
  vData := Cat(vPrefix, Cat(APlain, ConstBytes([$D3, $14])));
  vData := Cat(vData, RALSHA1Bytes(vData));
  CFBCrypt(AKey, ZeroIV, vData, True);
  Result := RALPGPWritePacket(CTagSEIPD, Cat(OneByte(1), vData));
end;

/// Decrypts a SEIPD body and checks the quick check bytes and the MDC.
function OpenSEIPD(const ABody: TBytes; const AKey: TBytes): TBytes;
var
  vData, vHash: TBytes;
  vLen: IntegerRAL;
begin
  if (Length(ABody) < 1 + 18 + 22) or (ABody[0] <> 1) then
  begin
    if (Length(ABody) > 0) and (ABody[0] <> 1) then
      FailUnsupported('encrypted data version ' + StringRAL(IntToStr(ABody[0])));
    raise ERALOpenPGP.Create(emPGPDecryptFailed);
  end;
  vData := Slice(ABody, 1, Length(ABody) - 1);
  CFBCrypt(AKey, ZeroIV, vData, False);
  if (vData[14] <> vData[16]) or (vData[15] <> vData[17]) then
    raise ERALOpenPGP.Create(emPGPDecryptFailed);
  vLen := Length(vData);
  if (vData[vLen - 22] <> $D3) or (vData[vLen - 21] <> $14) then
    raise ERALOpenPGP.Create(emPGPBadMDC);
  vHash := RALSHA1Bytes(Slice(vData, 0, vLen - 20));
  if not SameBytes(vHash, Slice(vData, vLen - 20, 20)) then
    raise ERALOpenPGP.Create(emPGPBadMDC);
  Result := Slice(vData, 18, vLen - 18 - 22);
end;

{ TRALPGPInflateStream }

constructor TRALPGPInflateStream.Create(ALimit: Int64);
begin
  inherited Create;
  FData := TMemoryStream.Create;
  FLimit := ALimit;
end;

destructor TRALPGPInflateStream.Destroy;
begin
  FData.Free;
  inherited Destroy;
end;

function TRALPGPInflateStream.GetSize: Int64;
begin
  Result := FData.Size;
end;

function TRALPGPInflateStream.Read(var Buffer; Count: Longint): Longint;
begin
  Result := FData.Read(Buffer, Count);
end;

function TRALPGPInflateStream.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;
begin
  Result := FData.Seek(Offset, Origin);
end;

function TRALPGPInflateStream.Write(const Buffer; Count: Longint): Longint;
begin
  if (FLimit > 0) and (FData.Position + Count > FLimit) then
    raise ERALOpenPGP.CreateFmt(ecPGPDecompressLimit, [FLimit]);
  Result := FData.Write(Buffer, Count);
end;

{ The data of a compressed packet, at most ALimit bytes (0 = no limit of its
  own; RALMaxDecompressedSize holds too). }
function Inflate(const ABody: TBytes; ALimit: Int64): TBytes;
var
  vIn: TMemoryStream;
  vOut: TRALPGPInflateStream;
  vComp: TRALCompressZLib;
begin
  if Length(ABody) < 1 then
    FailPacket('compressed data');
  case ABody[0] of
    0:
      begin
        Result := Slice(ABody, 1, Length(ABody) - 1);
        Exit;
      end;
    1, 2: ;
  else
    FailUnsupported('compression algorithm ' + StringRAL(IntToStr(ABody[0])));
  end;
  vIn := TMemoryStream.Create;
  vOut := TRALPGPInflateStream.Create(ALimit);
  vComp := TRALCompressZLib.Create;
  try
    PutBytes(vIn, Slice(ABody, 1, Length(ABody) - 1));
    vIn.Position := 0;
    if ABody[0] = 1 then
      vComp.Format := ctDeflate
    else
      vComp.Format := ctZLib;
    try
      vComp.DecompressTo(vIn, vOut);
    except
      on E: ERALOpenPGP do
        raise;
      on E: Exception do
        raise ERALOpenPGP.Create(Format(emPGPInflateFailed, [E.Message]));
    end;
    Result := StreamBytes(vOut.Data);
  finally
    vComp.Free;
    vOut.Free;
    vIn.Free;
  end;
end;

/// Fills AInfo from one signature over a document; the key is looked up in the ring.
procedure CheckSignature(ARing: TRALPGPKeyRing; const S: TPGPSig; const ADoc: TBytes;
  var AInfo: TRALPGPInfo);
var
  vKeyID, vDoc: TBytes;
  vCert: TRALPGPCert;
  vKey: TRALPGPKey;
  vOK: Boolean;
  vWhen: TDateTime;
begin
  AInfo.Signed := True;
  AInfo.HashAlgorithm := HashName(S.HashAlgo);
  if S.Created > 0 then
    AInfo.SigningTime := FromUnix(S.Created);
  if IsFingerprintSize(Length(S.IssuerFP)) then
    vKeyID := KeyIDOf(S.IssuerFP)
  else
    vKeyID := S.IssuerID;
  AInfo.SignerKeyID := HexOf(vKeyID);
  vCert := nil;
  vKey := nil;
  if Length(vKeyID) = 8 then
    vCert := ARing.FindByKeyID(vKeyID, vKey);
  if vCert = nil then
  begin
    AInfo.Error := StringRAL(emPGPSignerNotFound);
    Exit;
  end;
  AInfo.SignerKnown := True;
  AInfo.SignerFingerprint := vKey.GetFingerprint;
  if vCert.UserIDs.Count > 0 then
    AInfo.SignerUserID := StringRAL(vCert.UserIDs[0]);
  AInfo.SignerEmail := vCert.GetEmail;
  // a key the certificate does not let sign (flags, or a subkey without its back signature)
  if not vKey.GetCanSign then
  begin
    AInfo.Error := StringRAL(emPGPKeyCannotSign);
    Exit;
  end;
  if S.SigType = 1 then
    vDoc := ToCRLF(ADoc)
  else if S.SigType = 0 then
    vDoc := ADoc
  else
  begin
    AInfo.Error := StringRAL(Format(emPGPUnsupported, ['signature type ' + IntToStr(S.SigType)]));
    Exit;
  end;
  try
    vOK := VerifySig(vKey, S, vDoc);
  except
    on E: ERALException do
    begin
      AInfo.Error := StringRAL(E.Message);
      Exit;
    end;
  end;
  AInfo.SignatureValid := vOK;
  if not vOK then
  begin
    AInfo.Error := StringRAL(emPGPBadSignature);
    Exit;
  end;
  vWhen := AInfo.SigningTime;
  if vWhen = 0 then
    vWhen := RALNowUTC;
  AInfo.KeyExpired := vKey.Expired(vWhen) or vCert.GetPrimary.Expired(vWhen);
  AInfo.KeyRevoked := vKey.FRevoked or vCert.GetPrimary.FRevoked;
  if AInfo.KeyExpired then
    AInfo.Error := StringRAL(emPGPKeyExpired)
  else if AInfo.KeyRevoked then
    AInfo.Error := StringRAL(emPGPKeyRevoked)
  else
    AInfo.Valid := True;
end;

/// Checks every signature and reports the best one (the first valid, else the first).
procedure CheckSignatures(ARing: TRALPGPKeyRing; const AState: TPGPState; var AInfo: TRALPGPInfo);
var
  vInt: IntegerRAL;
  vTry, vBest: TRALPGPInfo;
  vHave: Boolean;
begin
  vHave := False;
  for vInt := 0 to High(AState.Sigs) do
  begin
    vTry := AInfo;
    CheckSignature(ARing, AState.Sigs[vInt], AState.Literal, vTry);
    if not vHave then
    begin
      vBest := vTry;
      vHave := True;
    end;
    if vTry.Valid then
    begin
      vBest := vTry;
      Break;
    end;
  end;
  if vHave then
    AInfo := vBest;
end;

/// Reads packets, decrypting and inflating as needed, into the state.
procedure ProcessPackets(AOwner: TRALOpenPGP; const AData: TBytes; ADepth: IntegerRAL;
  var AState: TPGPState);
var
  vPackets: TRALPGPPackets;
  vInt: IntegerRAL;
  vPKESK, vSKESK: TRALBytesArray;
  vSym, vSym2: Byte;
  vKey, vInner: TBytes;
  vSig: TPGPSig;
begin
  if ADepth > 8 then
    FailPacket('nesting too deep');
  vPackets := RALPGPReadPackets(AData);
  SetLength(vPKESK, 0);
  SetLength(vSKESK, 0);
  for vInt := 0 to High(vPackets) do
    case vPackets[vInt].Tag of
      CTagPKESK:
        begin
          SetLength(vPKESK, Length(vPKESK) + 1);
          vPKESK[High(vPKESK)] := vPackets[vInt].Body;
        end;
      CTagSKESK:
        begin
          SetLength(vSKESK, Length(vSKESK) + 1);
          vSKESK[High(vSKESK)] := vPackets[vInt].Body;
        end;
      CTagPadding:
        ;
      CTagSEIPD:
        begin
          if Length(vPackets[vInt].Body) = 0 then
            FailPacket('encrypted data');
          if not AOwner.OpenSession(vPKESK, vSym, vKey) and
            not AOwner.OpenSessionByPassword(vSKESK, vSym, vKey) then
          begin
            if (Length(vSKESK) > 0) and (Length(vPKESK) = 0) and (AOwner.Password = '') then
              FailUnsupported('passphrase-encrypted messages without a Password');
            raise ERALOpenPGP.Create(emPGPNotForKey);
          end;
          if vPackets[vInt].Body[0] = 2 then
          begin
            if not RALPGPSEIPD2Open(vPackets[vInt].Body, vKey, vInner, vSym2) then
              raise ERALOpenPGP.Create(emPGPDecryptFailed);
            vSym := vSym2;
          end
          else
          begin
            if vSym = 0 then
              FailUnsupported('a version 6 session key for version 1 encrypted data');
            vInner := OpenSEIPD(vPackets[vInt].Body, vKey);
          end;
          AState.Encrypted := True;
          AState.Cipher := SymName(vSym);
          ProcessPackets(AOwner, vInner, ADepth + 1, AState);
        end;
      CTagSED:
        FailUnsupported('encrypted data without an integrity check');
      CTagCompressed:
        begin
          { one compressed packet per message: nesting them would multiply the
            ratio past what MaxDecompressedSize allows for one }
          if AState.Inflated then
            FailPacket('more than one compressed packet');
          AState.Inflated := True;
          ProcessPackets(AOwner, Inflate(vPackets[vInt].Body, AOwner.MaxDecompressedSize),
            ADepth + 1, AState);
        end;
      CTagLiteral:
        if not AState.HasLiteral then
        begin
          if (Length(vPackets[vInt].Body) < 6) or
            (Length(vPackets[vInt].Body) < 6 + vPackets[vInt].Body[1]) then
            FailPacket('literal data');
          AState.Literal := Slice(vPackets[vInt].Body, 6 + vPackets[vInt].Body[1],
            Length(vPackets[vInt].Body) - 6 - vPackets[vInt].Body[1]);
          AState.HasLiteral := True;
        end;
      CTagSig:
        begin
          ParseSig(vPackets[vInt].Body, vSig);
          SetLength(AState.Sigs, Length(AState.Sigs) + 1);
          AState.Sigs[High(AState.Sigs)] := vSig;
        end;
    end;
end;

{ ---------------------------------------------------------------- TRALOpenPGP }

constructor TRALOpenPGP.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FAEAD := pgaOCB;
  FFormat := pgfAuto;
  FKeyKind := pkkEd25519;
  FKeyVersion := pkv4;
  FCipher := pgcAES256;
  FMaxDecompressedSize := RALPGPDefaultMaxDecompressedSize;
  FLock := TCriticalSection.Create;
  FRing := TRALPGPKeyRing.Create;
  FKeys := TStringList.Create;
  TStringList(FKeys).OnChange := Changed;
end;

function TRALOpenPGP.GenerateKey(const AUserID: StringRAL): TRALPGPCert;
begin
  if (FKeyKind in [pkkEd448, pkkEd448PostQuantum, pkkSLHDSA128s, pkkSLHDSA128f, pkkSLHDSA256s]) and
    (FKeyVersion <> pkv6) then
    FailUnsupported('this key kind needs version 6 keys');
  if (FKeyKind = pkkRSA) and (FKeyVersion = pkv6) then
    FailUnsupported('RSA keys are version 4 only');
  case FKeyKind of
    pkkEd25519:
      Result := KeyRing.GenerateEd25519(AUserID, FPassphrase, False, FKeyVersion);
    pkkEd25519PostQuantum:
      Result := KeyRing.GenerateEd25519(AUserID, FPassphrase, True, FKeyVersion);
    pkkEd448:
      Result := KeyRing.GenerateEd448(AUserID, FPassphrase, False);
    pkkEd448PostQuantum:
      Result := KeyRing.GenerateEd448(AUserID, FPassphrase, True);
    pkkSLHDSA128s:
      Result := KeyRing.GenerateSLHDSA(AUserID, FPassphrase, CAlgSLHDSA128s);
    pkkSLHDSA128f:
      Result := KeyRing.GenerateSLHDSA(AUserID, FPassphrase, CAlgSLHDSA128f);
    pkkSLHDSA256s:
      Result := KeyRing.GenerateSLHDSA(AUserID, FPassphrase, CAlgSLHDSA256s);
  else
    Result := KeyRing.GenerateRSA(AUserID, 3072, FPassphrase);
  end;
end;

destructor TRALOpenPGP.Destroy;
begin
  FKeys.Free;
  FRing.Free;
  FLock.Free;
  inherited Destroy;
end;

procedure TRALOpenPGP.Changed(Sender: TObject);
begin
  FLoaded := False;
end;

procedure TRALOpenPGP.EnsureLoaded;
begin
  FLock.Enter;
  try
    if FLoaded then
      Exit;
    if FKeys.Count > 0 then
      FRing.Import(StringRAL(FKeys.Text));
    if FKeyFile <> '' then
      FRing.ImportFile(FKeyFile);
    FLoaded := True;
  finally
    FLock.Leave;
  end;
end;

function TRALOpenPGP.GetRing: TRALPGPKeyRing;
begin
  EnsureLoaded;
  Result := FRing;
end;

procedure TRALOpenPGP.UnlockKey(AKey: TRALPGPKey);
begin
  FLock.Enter;
  try
    if AKey.GetIsLocked then
      AKey.Unlock(FPassphrase);
  finally
    FLock.Leave;
  end;
end;

function TRALOpenPGP.OwnCert: TRALPGPCert;
var
  vInt: IntegerRAL;
begin
  EnsureLoaded;
  Result := nil;
  if FSignerKey <> '' then
  begin
    Result := FRing.Find(FSignerKey);
    if (Result <> nil) and not Result.GetHasSecret then
      Result := nil;
  end
  else
    for vInt := 0 to FRing.Count - 1 do
      if FRing[vInt].GetHasSecret then
      begin
        Result := FRing[vInt];
        Break;
      end;
  if Result = nil then
    raise ERALOpenPGP.Create(emPGPNoSigningKey);
end;

function TRALOpenPGP.OwnSigningKey: TRALPGPKey;
begin
  Result := OwnCert.SigningKey;
  if Result = nil then
    raise ERALOpenPGP.Create(emPGPNoSigningKey);
  UnlockKey(Result);
end;

function TRALOpenPGP.OpenSession(const APKESK: TRALBytesArray; out ASym: Byte;
  out AKey: TBytes): Boolean;
var
  vInt, vC, vK: IntegerRAL;
  vKeyID: TBytes;
  vCand: TRALPGPKey;
  vCert: TRALPGPCert;
  vAny: Boolean;
  vInfo: IntegerRAL;

  function TryKey(AKeyObj: TRALPGPKey; const ABody: TBytes): Boolean;
  begin
    Result := False;
    if not AKeyObj.GetHasSecret or not (AKeyObj.FAlgorithm in [CAlgRSA, CAlgRSAEnc, CAlgECDH,
      CAlgX25519, CAlgX448, CAlgMLKEM768X25519, CAlgMLKEM1024X448]) then
      Exit;
    UnlockKey(AKeyObj);
    try
      Result := UnwrapSession(AKeyObj, ABody, ASym, AKey);
    except
      on E: Exception do
        Result := False;
    end;
  end;

begin
  Result := False;
  EnsureLoaded;
  for vInt := 0 to High(APKESK) do
  begin
    if Length(APKESK[vInt]) < 11 then
      Continue;
    if APKESK[vInt][0] = 3 then
    begin
      vKeyID := Slice(APKESK[vInt], 1, 8);
      vAny := True;
      for vK := 0 to 7 do
        if vKeyID[vK] <> 0 then
          vAny := False;
    end
    else if APKESK[vInt][0] = 6 then
    begin
      vInfo := APKESK[vInt][1];
      vAny := vInfo = 0;
      if not vAny then
      begin
        if (vInfo < 21) or (3 + vInfo > Length(APKESK[vInt])) then
          Continue;
        vKeyID := KeyIDOf(Slice(APKESK[vInt], 3, vInfo - 1));
      end;
    end
    else
      Continue;
    if vAny then
    begin
      for vC := 0 to FRing.Count - 1 do
        for vK := 0 to FRing[vC].KeyCount - 1 do
          if TryKey(FRing[vC].Keys[vK], APKESK[vInt]) then
          begin
            Result := True;
            Exit;
          end;
    end
    else
    begin
      vCert := FRing.FindByKeyID(vKeyID, vCand);
      if (vCert <> nil) and TryKey(vCand, APKESK[vInt]) then
      begin
        Result := True;
        Exit;
      end;
    end;
  end;
end;

function TRALOpenPGP.OpenSessionByPassword(const ASKESK: TRALBytesArray; out ASym: Byte;
  out AKey: TBytes): Boolean;
var
  vInt: IntegerRAL;
  vPass: TBytes;
begin
  Result := False;
  SetLength(AKey, 0);
  ASym := 0;
  if FPassword = '' then
    Exit;
  vPass := StrBytes(FPassword);
  for vInt := 0 to High(ASKESK) do
    try
      if UnwrapSKESK(ASKESK[vInt], vPass, ASym, AKey) then
      begin
        Result := True;
        Exit;
      end;
    except
      on E: ERALOpenPGP do
        raise;
      on E: Exception do
        ;
    end;
end;

function TRALOpenPGP.DecryptData(const AData: TBytes; out AInfo: TRALPGPInfo): TBytes;
var
  vState: TPGPState;
begin
  ResetInfo(AInfo);
  EnsureLoaded;
  vState.HasLiteral := False;
  vState.Encrypted := False;
  vState.Inflated := False;
  vState.Cipher := '';
  SetLength(vState.Sigs, 0);
  SetLength(vState.Literal, 0);
  ProcessPackets(Self, UnwrapArmor(AData), 0, vState);
  if not vState.HasLiteral then
    raise ERALOpenPGP.Create(emPGPNoContent);
  AInfo.Encrypted := vState.Encrypted;
  AInfo.ContentCipher := vState.Cipher;
  CheckSignatures(FRing, vState, AInfo);
  Result := vState.Literal;
end;

procedure TRALOpenPGP.VerifyDetached(const AData, ASignature: TBytes; out AInfo: TRALPGPInfo);
var
  vState: TPGPState;
begin
  ResetInfo(AInfo);
  EnsureLoaded;
  vState.HasLiteral := True;
  vState.Literal := AData;
  vState.Encrypted := False;
  vState.Inflated := False;
  SetLength(vState.Sigs, 0);
  ProcessPackets(Self, UnwrapArmor(ASignature), 0, vState);
  if Length(vState.Sigs) = 0 then
    raise ERALOpenPGP.Create(emPGPNoSignature);
  CheckSignatures(FRing, vState, AInfo);
end;

procedure TRALOpenPGP.VerifyClearSigned(const AText: StringRAL; out AContent: StringRAL;
  out AInfo: TRALPGPInfo);
var
  vStart, vPos, vNext, vSigAt, vEnd: IntegerRAL;
  vLine: StringRAL;
  vCanon, vOut: TMemoryStream;
  vFirst: Boolean;
  vType: StringRAL;
  vSigData: TBytes;
  vState: TPGPState;
begin
  ResetInfo(AInfo);
  EnsureLoaded;
  vStart := FindText('-----BEGIN PGP SIGNED MESSAGE-----', AText, 1);
  vSigAt := FindText(CLF + '-----BEGIN PGP SIGNATURE-----', AText, 1);
  if (vStart = 0) or (vSigAt = 0) or (vSigAt < vStart) then
    FailArmor('not a cleartext signature');
  vPos := vStart;
  while (vPos <= Length(AText)) and (AText[vPos] <> CLF) do
    Inc(vPos);
  Inc(vPos);
  while vPos < vSigAt do
  begin
    vNext := vPos;
    while (vNext <= Length(AText)) and (AText[vNext] <> CLF) do
      Inc(vNext);
    vLine := Copy(AText, vPos, vNext - vPos);
    vPos := vNext + 1;
    if (vLine = '') or (vLine = CCR) then
      Break;
  end;
  vCanon := TMemoryStream.Create;
  vOut := TMemoryStream.Create;
  try
    vFirst := True;
    while vPos <= vSigAt do
    begin
      vNext := vPos;
      while (vNext <= vSigAt) and (AText[vNext] <> CLF) do
        Inc(vNext);
      vLine := Copy(AText, vPos, vNext - vPos);
      vPos := vNext + 1;
      if (vLine <> '') and (vLine[Length(vLine)] = CCR) then
        Delete(vLine, Length(vLine), 1);
      if Copy(vLine, 1, 2) = '- ' then
        Delete(vLine, 1, 2);
      if not vFirst then
      begin
        PutStr(vOut, CLF);
        PutStr(vCanon, CCRLF);
      end;
      vFirst := False;
      PutStr(vOut, vLine);
      vEnd := Length(vLine);
      while (vEnd > 0) and (vLine[vEnd] in [' ', #9]) do
        Dec(vEnd);
      PutStr(vCanon, Copy(vLine, 1, vEnd));
      if vNext >= vSigAt then
        Break;
    end;
    AContent := StreamText(vOut);
    vState.HasLiteral := True;
    vState.Literal := StreamBytes(vCanon);
  finally
    vCanon.Free;
    vOut.Free;
  end;
  vState.Encrypted := False;
  vState.Inflated := False;
  SetLength(vState.Sigs, 0);
  vPos := vSigAt + 1;
  if not RALPGPDearmor(AText, vPos, vType, vSigData) then
    FailArmor('no signature block');
  ProcessPackets(Self, vSigData, 0, vState);
  if Length(vState.Sigs) = 0 then
    raise ERALOpenPGP.Create(emPGPNoSignature);
  CheckSignatures(FRing, vState, AInfo);
end;

function TRALOpenPGP.RecipientKeys(const ARecipients: TRALPGPCerts): TRALPGPKeys;
var
  vInt, vCount: IntegerRAL;
  vOwn: TRALPGPCert;
begin
  Result := nil;
  SetLength(Result, 0);
  vCount := 0;
  for vInt := 0 to High(ARecipients) do
  begin
    SetLength(Result, vCount + 1);
    Result[vCount] := ARecipients[vInt].EncryptionKey;
    if Result[vCount] = nil then
      raise ERALOpenPGP.Create(Format(emPGPNoEncryptionKey, [string(ARecipients[vInt].GetKeyID)]));
    Inc(vCount);
  end;
  if FEncryptToSelf then
  begin
    vOwn := OwnCert;
    SetLength(Result, vCount + 1);
    Result[vCount] := vOwn.EncryptionKey;
    if Result[vCount] = nil then
      raise ERALOpenPGP.Create(Format(emPGPNoEncryptionKey, [string(vOwn.GetKeyID)]));
    Inc(vCount);
  end;
  if (vCount = 0) and (FPassword = '') then
    raise ERALOpenPGP.Create(emPGPNoRecipient);
end;

function TRALOpenPGP.SignedPackets(const AData: TBytes): TBytes;
var
  vKey: TRALPGPKey;
  vTime: Cardinal;
  vOPS, vSalt: TBytes;
  vSigType: Byte;
begin
  vKey := OwnSigningKey;
  vTime := UnixNow;
  vSigType := 0;
  if vKey.FVersion = 6 then
  begin
    { RFC 9580 5.4: version, type, hash, algorithm, salt, fingerprint, nested flag; the
      salt of the signature is the one of the packet }
    vSalt := NewSigSalt(vKey);
    vOPS := Cat(ConstBytes([6, vSigType, SignHashOf(vKey), vKey.FAlgorithm, Length(vSalt)]),
      Cat(vSalt, Cat(vKey.FFingerprint, OneByte(1))));
    Result := Cat(RALPGPWritePacket(CTagOPS, vOPS), Cat(LiteralPacket(AData),
      RALPGPWritePacket(CTagSig, BuildSig(vKey, vSigType, nil, AData, vTime, vSalt))));
    Exit;
  end;
  if vKey.FAlgorithm in [CAlgEdDSA, CAlgEd25519] then
    vOPS := ConstBytes([3, vSigType, CHashSHA256, vKey.FAlgorithm])
  else
    vOPS := ConstBytes([3, vSigType, CHashSHA256, CAlgRSA]);
  vOPS := Cat(vOPS, Cat(Slice(vKey.FFingerprint, 12, 8), OneByte(1)));
  Result := Cat(RALPGPWritePacket(CTagOPS, vOPS), Cat(LiteralPacket(AData),
    RALPGPWritePacket(CTagSig, BuildSig(vKey, vSigType, nil, AData, vTime))));
end;

function TRALOpenPGP.EncryptBytes(const AData: TBytes; const ARecipients: TRALPGPCerts;
  ASign: Boolean): TBytes;
var
  vKeys: TRALPGPKeys;
  vSession, vPlain: TBytes;
  vSym, vAEAD: Byte;
  vInt: IntegerRAL;
  vV2: Boolean;
begin
  Result := nil;
  vKeys := RecipientKeys(ARecipients);
  if FCipher = pgcAES128 then
    vSym := CSymAES128
  else
    vSym := CSymAES256;
  vAEAD := AEADIdOf(FAEAD);
  case FFormat of
    pgfSEIPD1:
      vV2 := False;
    pgfSEIPD2:
      vV2 := True;
  else
    { the packet that every recipient's keys were made for }
    vV2 := Length(vKeys) > 0;
    for vInt := 0 to High(vKeys) do
      if vKeys[vInt].FVersion <> 6 then
        vV2 := False;
  end;
  if ASign then
    vPlain := SignedPackets(AData)
  else
    vPlain := LiteralPacket(AData);
  vSession := RandomBytes(SymKeySize(vSym));
  SetLength(Result, 0);
  for vInt := 0 to High(vKeys) do
    Result := Cat(Result, PKESKPacket(vKeys[vInt], vSym, vSession, vV2));
  if FPassword <> '' then
    Result := Cat(Result, SKESKPacket(StrBytes(FPassword), vSym, vAEAD, vSession, vV2));
  if vV2 then
    Result := Cat(Result, RALPGPWritePacket(CTagSEIPD, RALPGPSEIPD2Build(vPlain, vSession,
      vSym, vAEAD, PGP_CHUNK_DEFAULT)))
  else
    Result := Cat(Result, BuildSEIPD(vPlain, vSym, vSession));
end;

function TRALOpenPGP.Armored(const AData: TBytes; const AType: StringRAL; AArmor: Boolean): TBytes;
begin
  if AArmor then
    Result := StrBytes(RALPGPArmor(AData, AType))
  else
    Result := AData;
end;

function TRALOpenPGP.EncryptData(const AData: TBytes; const ARecipients: array of TRALPGPCert;
  ASign, AArmor: Boolean): TBytes;
var
  vCerts: TRALPGPCerts;
  vInt: IntegerRAL;
begin
  SetLength(vCerts, Length(ARecipients));
  for vInt := 0 to High(ARecipients) do
    vCerts[vInt] := ARecipients[vInt];
  Result := Armored(EncryptBytes(AData, vCerts, ASign), 'MESSAGE', AArmor);
end;

function TRALOpenPGP.SignData(const AData: TBytes; ADetached, AArmor: Boolean): TBytes;
var
  vKey: TRALPGPKey;
begin
  if ADetached then
  begin
    vKey := OwnSigningKey;
    Result := Armored(RALPGPWritePacket(CTagSig, BuildSig(vKey, 0, nil, AData, UnixNow)),
      'SIGNATURE', AArmor);
  end
  else
    Result := Armored(SignedPackets(AData), 'MESSAGE', AArmor);
end;

{ ---------------------------------------------------------------- PGP/MIME }

/// The addresses of the message as certificates of the ring.
function TRALOpenPGP.MessageRecipients(AMessage: TRALMailMessage): TRALPGPCerts;
var
  vList: TStringList;
  vInt: IntegerRAL;
  vCert: TRALPGPCert;
begin
  Result := nil;
  EnsureLoaded;
  SetLength(Result, 0);
  vList := TStringList.Create;
  try
    AMessage.AllRecipients(vList);
    for vInt := 0 to vList.Count - 1 do
    begin
      vCert := FRing.FindByEmail(StringRAL(vList[vInt]));
      if vCert = nil then
        raise ERALOpenPGP.Create(Format(emPGPNoKeyFor, [vList[vInt]]));
      SetLength(Result, Length(Result) + 1);
      Result[High(Result)] := vCert;
    end;
  finally
    vList.Free;
  end;
end;

function TRALOpenPGP.SignBytes(const AMessage: TBytes): TBytes;
var
  vSplit: TMsgSplit;
  vEntity, vSig: TBytes;
  vBoundary: StringRAL;
  vOut: TMemoryStream;
  vKey: TRALPGPKey;
begin
  vKey := OwnSigningKey;
  SplitMessage(AMessage, vSplit);
  vEntity := ToCRLF(Cat(Cat(vSplit.Entity, StrBytes(CCRLF)), vSplit.Body));
  vSig := StrBytes(RALPGPArmor(RALPGPWritePacket(CTagSig, BuildSig(vKey, 0, nil, vEntity, UnixNow)),
    'SIGNATURE'));
  vBoundary := NewBoundary;
  vOut := TMemoryStream.Create;
  try
    PutBytes(vOut, vSplit.Outer);
    if not HasMimeVersion(vSplit.Outer) then
      PutStr(vOut, 'MIME-Version: 1.0' + CCRLF);
    PutStr(vOut, 'Content-Type: multipart/signed; protocol="application/pgp-signature";' +
      ' micalg=pgp-sha256; boundary="' + vBoundary + '"' + CCRLF + CCRLF);
    PutStr(vOut, 'This is an OpenPGP/MIME signed message (RFC 4880 and 3156)' + CCRLF + CCRLF);
    PutStr(vOut, '--' + vBoundary + CCRLF);
    PutBytes(vOut, vEntity);
    PutStr(vOut, CCRLF + '--' + vBoundary + CCRLF);
    PutStr(vOut, 'Content-Type: application/pgp-signature; name="signature.asc"' + CCRLF);
    PutStr(vOut, 'Content-Description: OpenPGP digital signature' + CCRLF);
    PutStr(vOut, 'Content-Disposition: attachment; filename="signature.asc"' + CCRLF + CCRLF);
    PutBytes(vOut, ToCRLF(vSig));
    PutStr(vOut, CCRLF + '--' + vBoundary + '--' + CCRLF);
    Result := StreamBytes(vOut);
  finally
    vOut.Free;
  end;
end;

function TRALOpenPGP.EncryptMessage(const AMessage: TBytes; const ARecipients: TRALPGPCerts;
  ASign: Boolean): TBytes;
var
  vSplit: TMsgSplit;
  vEntity, vArmor: TBytes;
  vBoundary: StringRAL;
  vOut: TMemoryStream;
begin
  SplitMessage(AMessage, vSplit);
  vEntity := ToCRLF(Cat(Cat(vSplit.Entity, StrBytes(CCRLF)), vSplit.Body));
  vArmor := StrBytes(RALPGPArmor(EncryptBytes(vEntity, ARecipients, ASign), 'MESSAGE'));
  vBoundary := NewBoundary;
  vOut := TMemoryStream.Create;
  try
    PutBytes(vOut, vSplit.Outer);
    if not HasMimeVersion(vSplit.Outer) then
      PutStr(vOut, 'MIME-Version: 1.0' + CCRLF);
    PutStr(vOut, 'Content-Type: multipart/encrypted; protocol="application/pgp-encrypted";' +
      ' boundary="' + vBoundary + '"' + CCRLF + CCRLF);
    PutStr(vOut, 'This is an OpenPGP/MIME encrypted message (RFC 4880 and 3156)' + CCRLF + CCRLF);
    PutStr(vOut, '--' + vBoundary + CCRLF);
    PutStr(vOut, 'Content-Type: application/pgp-encrypted' + CCRLF);
    PutStr(vOut, 'Content-Description: PGP/MIME version identification' + CCRLF + CCRLF);
    PutStr(vOut, 'Version: 1' + CCRLF + CCRLF);
    PutStr(vOut, '--' + vBoundary + CCRLF);
    PutStr(vOut, 'Content-Type: application/octet-stream; name="encrypted.asc"' + CCRLF);
    PutStr(vOut, 'Content-Description: OpenPGP encrypted message' + CCRLF);
    PutStr(vOut, 'Content-Disposition: inline; filename="encrypted.asc"' + CCRLF + CCRLF);
    PutBytes(vOut, ToCRLF(vArmor));
    PutStr(vOut, CCRLF + '--' + vBoundary + '--' + CCRLF);
    Result := StreamBytes(vOut);
  finally
    vOut.Free;
  end;
end;

procedure TRALOpenPGP.Encrypt(AMessage: TRALMailMessage; AOut: TStream);
var
  vMem: TMemoryStream;
begin
  vMem := TMemoryStream.Create;
  try
    AMessage.SaveToStream(vMem);
    PutBytes(AOut, EncryptMessage(StreamBytes(vMem), MessageRecipients(AMessage), False));
  finally
    vMem.Free;
  end;
end;

procedure TRALOpenPGP.Encrypt(AMessage: TRALMailMessage; const ARecipients: array of TRALPGPCert;
  AOut: TStream);
var
  vMem: TMemoryStream;
  vCerts: TRALPGPCerts;
  vInt: IntegerRAL;
begin
  SetLength(vCerts, Length(ARecipients));
  for vInt := 0 to High(ARecipients) do
    vCerts[vInt] := ARecipients[vInt];
  vMem := TMemoryStream.Create;
  try
    AMessage.SaveToStream(vMem);
    PutBytes(AOut, EncryptMessage(StreamBytes(vMem), vCerts, False));
  finally
    vMem.Free;
  end;
end;

procedure TRALOpenPGP.EncryptStream(AIn: TStream; const ARecipients: array of TRALPGPCert;
  AOut: TStream);
var
  vCerts: TRALPGPCerts;
  vInt: IntegerRAL;
begin
  SetLength(vCerts, Length(ARecipients));
  for vInt := 0 to High(ARecipients) do
    vCerts[vInt] := ARecipients[vInt];
  PutBytes(AOut, EncryptMessage(ReadAll(AIn), vCerts, False));
end;

procedure TRALOpenPGP.Sign(AMessage: TRALMailMessage; AOut: TStream);
var
  vMem: TMemoryStream;
begin
  vMem := TMemoryStream.Create;
  try
    AMessage.SaveToStream(vMem);
    PutBytes(AOut, SignBytes(StreamBytes(vMem)));
  finally
    vMem.Free;
  end;
end;

procedure TRALOpenPGP.SignAndEncrypt(AMessage: TRALMailMessage; AOut: TStream);
var
  vMem: TMemoryStream;
begin
  vMem := TMemoryStream.Create;
  try
    AMessage.SaveToStream(vMem);
    PutBytes(AOut, EncryptMessage(StreamBytes(vMem), MessageRecipients(AMessage), True));
  finally
    vMem.Free;
  end;
end;

procedure TRALOpenPGP.SignAndEncrypt(AMessage: TRALMailMessage;
  const ARecipients: array of TRALPGPCert; AOut: TStream);
var
  vMem: TMemoryStream;
  vCerts: TRALPGPCerts;
  vInt: IntegerRAL;
begin
  SetLength(vCerts, Length(ARecipients));
  for vInt := 0 to High(ARecipients) do
    vCerts[vInt] := ARecipients[vInt];
  vMem := TMemoryStream.Create;
  try
    AMessage.SaveToStream(vMem);
    PutBytes(AOut, EncryptMessage(StreamBytes(vMem), vCerts, True));
  finally
    vMem.Free;
  end;
end;

procedure TRALOpenPGP.SignStream(AIn, AOut: TStream);
begin
  PutBytes(AOut, SignBytes(ReadAll(AIn)));
end;

procedure TRALOpenPGP.Open(AIn: TStream; AMessage: TRALMailMessage; out AInfo: TRALPGPInfo);
var
  vOut: TMemoryStream;
begin
  vOut := TMemoryStream.Create;
  try
    OpenStream(AIn, vOut, AInfo);
    vOut.Position := 0;
    AMessage.LoadFromStream(vOut);
  finally
    vOut.Free;
  end;
end;

procedure TRALOpenPGP.OpenStream(AIn, AOut: TStream; out AInfo: TRALPGPInfo);
var
  vData, vContent, vSignature: TBytes;
  vSplit: TMsgSplit;
  vInfo: TRALPGPInfo;
  vLevel: IntegerRAL;
  vType, vBoundary, vProtocol: StringRAL;
  vDone, vSigned: Boolean;
begin
  ResetInfo(AInfo);
  EnsureLoaded;
  vData := ReadAll(AIn);
  vSigned := False;
  for vLevel := 1 to 8 do
  begin
    SplitMessage(vData, vSplit);
    vType := RALMailHeaderMain(vSplit.ContentType);
    vDone := True;
    if vType = 'multipart/signed' then
    begin
      vBoundary := RALMailHeaderParam(vSplit.ContentType, 'boundary');
      vProtocol := LowerAscii(RALMailHeaderParam(vSplit.ContentType, 'protocol'));
      if (RALMailPos('pgp-signature', vProtocol) > 0) and (vBoundary <> '') and
        SignedParts(vSplit.Body, vBoundary, vContent, vSignature) then
      begin
        SplitMessage(vSignature, vSplit);
        vContent := ToCRLF(vContent);
        try
          VerifyDetached(vContent, vSplit.Body, vInfo);
        except
          on E: ERALException do
          begin
            ResetInfo(vInfo);
            vInfo.Signed := True;
            vInfo.Error := StringRAL(E.Message);
          end;
        end;
        if not vSigned then
        begin
          vSigned := True;
          vInfo.Encrypted := AInfo.Encrypted;
          vInfo.ContentCipher := AInfo.ContentCipher;
          AInfo := vInfo;
        end;
        SplitMessage(vData, vSplit);
        vData := Assemble(vSplit.Outer, vContent);
        vDone := False;
      end;
    end
    else if vType = 'multipart/encrypted' then
    begin
      vBoundary := RALMailHeaderParam(vSplit.ContentType, 'boundary');
      vProtocol := LowerAscii(RALMailHeaderParam(vSplit.ContentType, 'protocol'));
      if (RALMailPos('pgp-encrypted', vProtocol) > 0) and (vBoundary <> '') and
        SignedParts(vSplit.Body, vBoundary, vContent, vSignature) then
      begin
        SplitMessage(vSignature, vSplit);
        vContent := DecryptData(vSplit.Body, vInfo);
        AInfo.Encrypted := True;
        AInfo.ContentCipher := vInfo.ContentCipher;
        if vInfo.Signed and not vSigned then
        begin
          vSigned := True;
          vInfo.Encrypted := True;
          AInfo := vInfo;
        end;
        SplitMessage(vData, vSplit);
        vData := Assemble(vSplit.Outer, vContent);
        vDone := False;
      end;
    end;
    if vDone then
      Break;
  end;
  PutBytes(AOut, vData);
end;

procedure TRALOpenPGP.SetKeyFile(const AValue: string);
begin
  FKeyFile := AValue;
  Changed(Self);
end;

procedure TRALOpenPGP.SetKeys(AValue: TStrings);
begin
  FKeys.Assign(AValue);
end;

procedure TRALOpenPGP.SetPassphrase(const AValue: StringRAL);
begin
  FPassphrase := AValue;
end;

procedure TRALOpenPGP.SetSignerKey(const AValue: StringRAL);
begin
  FSignerKey := AValue;
end;

end.
