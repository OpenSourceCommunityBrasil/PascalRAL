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
  end;

implementation

end.
