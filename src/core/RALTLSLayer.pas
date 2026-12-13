{ The one point where the TLS of RAL reaches an engine (PLANO_SSL_UNIFICADO).
  The core knows only this interface: a TLS plugin (RALPluginSSLPackage)
  implements it over the OpenSSL of RALNetPackage, and an engine that asks it
  serves HTTPS with the plugin's profile instead of its own SSL properties.
  An engine that finds a layer on its server takes the layer's word, whatever
  its own SSL.Enabled says; with no layer nothing changes. }
unit RALTLSLayer;

{$I PascalRAL.inc}

interface

uses
  RALTypes;

type
  { The TLS an engine may ask of its server. The reference is not counted: the
    implementor is a component, which clears it from the server when it goes }
  IRALTLSLayer = interface
    ['{5E1C0B7A-3D24-4B7F-9C1E-2A6D8F40B9E3}']
    { Whether the server serves HTTPS: the plugin's switch, which rules over
      the SSL.Enabled of the engine }
    function TLSLayerEnabled: boolean;
    { A new server context of the layer's profile (a TRALTLSContext of
      RALNetPackage) that offers AALPN and that the caller frees; nil when the
      layer is off }
    function CreateNativeContext(const AALPN: StringRAL): TObject;
    { The profile as files, for an engine whose library loads only files
      (Indy, fpHTTP...): False when the layer holds its certificate as PEM
      text or has none; AMinTLS13 says TLS 1.3 is the lowest version }
    function TLSLayerFiles(out ACertFile, AKeyFile,
      AKeyPassword: StringRAL; out AMinTLS13: boolean): boolean;
    { The profile as PEM text (a file is read), for an engine whose library
      takes the text: False when the layer has no certificate }
    function TLSLayerPEM(out ACertPEM, AKeyPEM,
      AKeyPassword: StringRAL): boolean;
    { For an engine whose library has no TLS (Sagui, AdvancedHTTP): the layer
      listens on APort of every address, ends TLS there and forwards the bytes,
      plain, to ABackendPort of this machine, where the engine listens on the
      loopback only. False when the layer is off or cannot listen }
    function TLSLayerTerminate(APort, ABackendPort: IntegerRAL;
      const AALPN: StringRAL): boolean;
    { Stops what TLSLayerTerminate started (the engine calls it when it stops) }
    procedure TLSLayerUnterminate;
    { The terminator, when running, serves the layer's profile of now from the
      next connection on, and the connections open keep the one they have: a
      new certificate goes in without stopping the listener }
    procedure TLSLayerReload;
    { The client behind a connection the terminator forwarded: ABackendPort is
      the port the engine saw the connection come from (always the loopback) }
    function TLSLayerPeer(ABackendPort: IntegerRAL; out AAddress: StringRAL;
      out APort: IntegerRAL): boolean;
  end;

  { The TLS an engine may ask of its client: whom to trust and which certificate
    to show, apart from the server's. The reference is not counted: the
    implementor is a component, which clears it from the client when it goes }
  IRALTLSClientLayer = interface
    ['{8B3D6F21-47A9-4C0E-B1D5-9E27C4A06F58}']
    { Whether the client uses the layer: its switch. Off, the engine goes on
      with its own rules }
    function TLSClientEnabled: boolean;
    { Gives a client context of RALNetPackage (a TRALTLSContext, in AContext)
      the layer's trust (its CAs, the system's or both), its client
      certificate and its lowest version }
    procedure ConfigureClientContext(AContext: TObject);
    { The profile as files, for an engine whose library loads only files:
      ACAFile is a PEM bundle (empty: the system's CAs), the certificate and
      key are empty without a client certificate. False when the layer holds
      its certificate as PEM text }
    function TLSClientFiles(out ACAFile, ACertFile, AKeyFile,
      AKeyPassword: StringRAL; out AMinTLS13: boolean): boolean;
    { A text that changes when the profile changes, for the engines that share
      a connection between clients (never shared between different ones) }
    function TLSClientKey: StringRAL;
  end;

implementation

end.
