---
paths:
  - "shared/**"
  - "service/**/*HttpApi.scala"
  - "service/**/*Dtos.scala"
---

# Modulo `shared`: il contratto JSON dell'API

`shared/src/main/scala/io/github/nicolasfara/rstmanager/api/` contiene i DTO
di ogni endpoint con i loro codec circe. È un cross project puro
(`sbt-scalajs-crossproject`, `CrossType.Pure`): gli stessi sorgenti si compilano
due volte, `sharedJVM` per il `service` e `sharedJS` per il `frontend`
(con sbt 2 le dipendenze usano `%%`, che sceglie l'artefatto della
piattaforma). Esiste una sola definizione di ogni payload, quindi backend e
SPA non possono divergere.

## Regole

- **Solo dati e circe.** Niente dominio, iron, cats, tapir o `IO`: il modulo
  deve compilare su Scala.js. Le conversioni stanno nel service.
- Unica eccezione: il package `api.list`, la semantica pura delle liste paginate
  sui DTO (`ListQuery`, `Page`, `SearchTerms`, `Sorting`, `ListSearch`, `XList`).
  Il server la esegue, la SPA usa gli stessi nomi di parametri e colonne. Niente
  `java.util.Locale`: su Scala.js non esiste e se ne accorge solo il linker
  (usa `LowerCase`), quindi prova anche `sbt sharedJS/test`.
- Un file per bounded context (`HrDtos`, `CustomerDtos`, `WorkDtos`,
  `PlanningDtos`, `WarehouseDtos`), riesportato da `Dtos`. I codec stanno
  nell'oggetto che contiene il DTO: si trovano dall'implicit scope, senza
  import.
- Evoluzione: un campo aggiunto a una risposta è `Option` oppure ha un default
  e il codec `ConfiguredCodec.derived(using withDefaults)`. Una SPA aperta prima
  del deploy deve continuare a leggere le risposte nuove, e il backend deve
  accettare richieste vecchie. Non rinominare né togliere campi (vedi
  `event-schema.md`).

## Lato service

L'`XHttpApi` (o `XDtos`) riesporta i DTO dove stavano prima, così i chiamanti
non cambiano:

```scala
object SupplierHttpApi:
  export io.github.nicolasfara.rstmanager.api.WarehouseDtos.{ SupplierRequest, SupplierResponse }

  given supplierRequestOps: AnyRef with
    extension (dto: SupplierRequest)
      def toDomain(id: UUID): ValidatedNec[String, SupplierInfo] =
        import dto.*
        ...

  given supplierResponseCompanionOps: AnyRef with
    extension (companion: WarehouseDtos.SupplierResponse.type)
      def fromDomain(supplier: StoredSupplier): SupplierResponse = ...

  given Schema[SupplierRequest] = Schema.derived
```

- Ciò che è del service (`toDomain`, `toCommand`, `fromDomain`, `example`) va in
  un'extension **dentro un `given`**. Così extension con lo stesso nome
  (`example`, `fromDomain`) definite in oggetti diversi non si oscurano: il
  compilatore sceglie in base al tipo del ricevente.
- Il ricevente di un'extension su companion usa il percorso condiviso
  (`WarehouseDtos.SupplierResponse.type`), non l'alias esportato: con l'alias
  il compilatore non trova l'extension.
- Chi usa queste extension da un altro oggetto, o da un test, importa
  `XHttpApi.given`: il wildcard `*` non include i given.
- Gli schemi tapir (`given Schema[X] = Schema.derived`) restano nel service.
