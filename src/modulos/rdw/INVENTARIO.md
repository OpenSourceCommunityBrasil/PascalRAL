# Inventario do RDW (modulo `rdw`, etapa R0)

Gerado em 22/12/2026 dos fontes: `api-rdw-1.4.json` (RDW143GitHub/CORE/Source: 97 componentes
registrados com fonte) e `api-rdw-2.1.json` (sf/branch/dev/CORE/Source, a referencia da 2.1: 65).
So nomes (classe, unit, propriedades `published` da propria classe, componentes registrados nas
paletas); nenhum codigo do RDW. Alvo: RAL 2.0 (classes conferidas em `src/api/api-2.0.json`).

Destino de cada item: **regra** (a migracao faz, `rdw-*-2.0.json`), **regra pendente** (o RAL tem o
equivalente, a regra ainda nao foi escrita), **lacuna** (o RAL nao tem; o relatorio diz o que foi
ajustado e o que falta, por componente) ou **justificativa** (nao e do RDW ou so existe na IDE).

| componente (1.4 / 2.1) | destino no RAL 2.0 | situacao |
| --- | --- | --- |
| `TRESTServicePooler` / `TRESTDWIdServicePooler` | `TRALIndyServer` | regra (`2.0/rdw-servidor-classe`) |
| `TRESTDWServiceSynPooler` (1.4, Synopse) | `TRALSynopseServer` | regra pendente |
| `TRESTDWfpHttpServicePooler` (2.1) | `TRALfpHttpServer` | regra pendente |
| `TRESTServiceCGI`, `TDWCGIRunner` (1.4) | `TRALCGIServer` | regra pendente |
| `TDWISAPIRunner` (1.4) | `TRALWebBrokerServer` (ISAPI) | regra pendente |
| `TRESTDWIcsServicePooler`, `TRESTDWHttpDefServicePooler` (2.1) | nenhum engine ICS/HttpDef | **lacuna**: vira `TRALIndyServer` e o item diz para trocar de engine se precisar |
| `TRESTClientPooler`, `TDWClientREST` / `TRESTDWIdClientREST`, `TRESTDWIdClientPooler` | `TRALClient` | regra (`2.0/rdw-cliente-*`) |
| `TDWClientEvents` / `TRESTDWClientEvents` | chamada de rota pelo `TRALClient` | regra pendente (R5) |
| `TDWServerEvents` / `TRESTDWServerEvents` | rotas de um `TRALModuleRoutes` | regra pendente (R4) |
| `TServerMethodDataModule` | `TRALModuleRoutes` (classe-base do DataModule) | regra pendente (R4) |
| `TDWServerContext`, `TDWContextRules` / `TRESTDWServerContext`, `TRESTDWContextRules` | `TRALViewModule`/`TRALWebModule` (arquivos e rotas) | regra pendente; **lacuna**: HTML com tags de codigo ("webpascal") |
| `TRESTDWIdServerRoutes`, `TRESTDWIdClientRoutes` (2.1) | rotas do `TRALServer` / chamada pelo `TRALClient` | regra pendente |
| `TRESTDWIdProxyRequest` (2.1) | `TRALProxyModule` | regra pendente |
| `TRESTDWAuthBasic` (2.1) | `TRALServerBasicAuth` | regra pendente |
| `TRESTDWAuthToken` (2.1) | `TRALServerJWTAuth` | regra pendente; token proprio do RDW e **lacuna** (formato diferente) |
| `TRESTDWAuthOAuth` (2.1) | `TRALServerOAuth2` | regra pendente |
| `TRESTDWSelfSigned` (2.1) | `TRALSelfSignedPlugin` | regra pendente |
| `AuthenticationOptions`, `CORS`, `CriptOptions`, `SSL*` do servidor | plugins `TRALServerBasicAuth`, `TRALCORSPlugin`, `TRALCriptoPlugin`, TLS | hoje item manual por propriedade; regra pendente |
| `TRESTDWPoolerDB` | `TRALDBModule` | regra pendente (R5) |
| `TRESTDWDataBase` (1.4), `TRESTDWIdDatabase` (2.1) | `TRALDBConnection` | regra pendente (R5) |
| `TRESTDWClientSQL`, `TRESTDWTable`, `TRESTDWStoredProc`/`TRESTDWStoredProcedure` | datasets do RAL (`TRALDBBufDataset`, `TRALDBFDMemTable`, `TRALDBZMemTable`) | regra pendente (R5) |
| `TRESTDWUpdateSQL` | `TRALDBUpdateSQL` | regra pendente (R5) |
| `TDWMemtable` / `TRESTDWMemTable` | `TRALDBBufDataset` | regra pendente (R5) |
| drivers FireDAC, Zeos, SQLDB (`TRESTDWDriverFD`, `TRESTDWDriverZeos`, `TRESTDWFireDACDriver`, `TRESTDWZeosDriver`, `TRESTDWLazarusDriver`, `TRESTDWNativeLink*`) | conexao da biblioteca do usuario no `TRALDBModule` | regra pendente (R5) |
| drivers AnyDAC, Apollo, MyDAC, UniDAC, IBDAC, Interbase, ADO, DBExpress, `TRESTDWDriverRDW` | nenhum | **lacuna** (ja listados no conversor como `cSemEquivalente`) |
| `TRESTDWPoolerList`, `TRESTDWIdPoolerList` | nenhum (o RAL tem `TRALBalancer`, outro modelo) | **lacuna** |
| `TDWMassiveCache`, `TDWMassiveSQLCache` / `TRESTDWMassiveCache`, `TRESTDWMassiveSQLCache`, `OnMassive*` | escrita pelo `TRALDBModule`/`TRALDBCrudModule` | **lacuna** parcial (so o que o RAL cobre) |
| `TRESTDWBatchMove` | nenhum | **lacuna** |
| `TRESTDWBufferDB` | nenhum | **lacuna** |
| `TDWResponseTranslator` / `TRESTDWResponseTranslator` | nenhum | **lacuna** |
| `TRESTDWServiceNotification`, `TRESTDWClientNotification` (1.4) | nenhum | **lacuna** (notificacao de servico) |
| `TRESTDW*FirebaseCloudMessaging` (2.1) | nenhum | **lacuna** |
| `TRESTDWVideoPlayer`, `TRESTDWServerVideoStream`, `TRESTDWVideoLiveBuffer` (2.1) | nenhum | **lacuna** |
| `TRESTDWjClientLAMW*` (2.1, Android LAMW) | nenhum | **lacuna** |
| `TRESTDWShellService` (2.1) | nenhum | **lacuna** (servico do SO) |
| `TRESTDWHTMLEditor`, `TRESTDWFMXHTMLEditor` | so existe na IDE | justificativa |
| `TTnt*`, `TBega*`, `THtmlViewer`, `TFrame*`, `Tht*` | bibliotecas de terceiros embutidas no repositorio do RDW (TntUnicodeVcl, HtmlViewer) | justificativa: nao sao do RDW; o migrador nao mexe |

## Lacunas para o dono decidir (D-RDW5)

Nenhuma bloqueia a migracao (o relatorio lista por componente o que foi ajustado e o que falta):
1. Massive por registro (`OnMassive*`, `TRESTDWMassiveBuffer`) e `BatchMove`.
2. Webpascal (HTML com tags de codigo) em `TDWServerContext`.
3. Drivers de banco alem de FireDAC, Zeos e SQLDB.
4. Notificacao de servico e callback (`TRESTDWServiceNotification`).
5. Engines ICS e HttpDef.
6. `TRESTDWResponseTranslator`, `TRESTDWBufferDB`, FCM, video e servico do SO.
7. Token proprio do RDW (formato).
