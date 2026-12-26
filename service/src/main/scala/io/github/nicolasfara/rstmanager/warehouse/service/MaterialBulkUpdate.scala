package io.github.nicolasfara.rstmanager.warehouse.service

import io.github.nicolasfara.rstmanager.warehouse.domain.{ SignedQuantity, UnitOfMeasure, UnitPrice }
import io.github.nicolasfara.rstmanager.warehouse.domain.material.*
import io.github.nicolasfara.rstmanager.warehouse.domain.supplier.{ Supplier, SupplierId }
import io.github.nicolasfara.rstmanager.warehouse.service.MaterialImport.*

import cats.data.NonEmptyChain
import cats.syntax.all.*
import com.github.nscala_time.time.Imports.LocalDate
import io.github.iltotore.iron.{ :|, autoRefine }

/**
 * The bulk update of the active materials from an Excel workbook (`.xlsx`): the template ([[template]], one row per MPN of every active material) is
 * downloaded, edited (formulas included), and loaded back (`POST /warehouse/materials/bulk-update`).
 *
 * The sheet has the import's columns ([[MaterialImport]]) plus GIACENZA ([[columns]]), read the same way; a problem of the file as a whole rejects
 * it. Rows with the same CODICE are one material, and only active materials are updated: an unknown code is listed and left out, a material missing
 * from the file stays as it is. For a material of the file:
 *   - unit, description (required), type, customer price, and notes are replaced by the file's (a blank TIPOLOGIA or NOTE clears it); the rows of a
 *     code agree on them, like in the import;
 *   - every FORNITORE + CODICE MPN adds the MPN or replaces its supplier description and expected cost; the MPNs missing from the file stay. The
 *     supplier is the one of the material's MPN with that code and supplier name, otherwise the active supplier with the name (none is created);
 *   - a GIACENZA different from today's stock becomes an adjustment ([[reason]]) by the difference, dated today; blank leaves the stock as it is.
 *
 * The decisions are dry-run on the stored state ([[MaterialAggregate.update]], then [[MaterialAggregate.adjust]]), so every domain rule (the unit
 * locked by movements, whole pieces, non-negative stock) is checked here. A problem of a row ignores the whole material; a material without
 * differences writes nothing.
 *
 * Everything here is pure; the service reads the warehouse, draws the movement ids ([[codes]]), and writes the plan.
 */
object MaterialBulkUpdate:
  /** The columns the sheet requires, in the order of the template. */
  val columns: List[Column] = Column.values.toList

  /** The reason of the adjustments the update records. */
  val reason: String :| MovementReason = "Aggiornamento da Excel"

  /** The reason an adjustment is voided with when the update that wrote it is undone. */
  val voidReason: String :| MovementReason = "Annullato: aggiornamento da Excel interrotto"

  /** The name of the template sheet. */
  val sheetName: String = "Aggiornamento"

  /** The rows of the first sheet of `bytes`, which must have every one of [[columns]]; see [[MaterialImport.readSheet]]. */
  def readSheet(bytes: Array[Byte]): Either[NonEmptyChain[Problem], List[ImportRow]] = MaterialImport.readSheet(bytes, columns)

  /** The (normalized) codes of the rows: each may need the id of an adjustment, which the service draws. */
  def codes(rows: List[ImportRow]): List[String] = MaterialImport.draft(rows).codes

  /**
   * What the rows are checked against.
   *
   * @param materials
   *   The active materials, with their stock.
   * @param suppliers
   *   The active suppliers, matched by name for an MPN new to its material.
   * @param supplierNames
   *   The names of the suppliers of the materials' MPNs, deleted ones included: an MPN a material has keeps its supplier.
   * @param movementIds
   *   The id of the adjustment of each code ([[codes]]).
   */
  final case class UpdateContext(
      today: LocalDate,
      materials: List[MaterialRecord],
      suppliers: List[Supplier],
      supplierNames: Map[SupplierId, String],
      movementIds: Map[String, MovementId],
  ):
    /** The active suppliers by name ([[MaterialImport.supplierKey]]), in the order of [[suppliers]]. */
    lazy val activeByKey: Map[String, List[Supplier]] = suppliers.groupBy(supplier => supplierKey(supplier.name))

  /** A stock adjustment to record: `delta` brings the stock to `target`. */
  final case class PlannedAdjustment(movementId: MovementId, delta: SignedQuantity, target: SignedQuantity) derives CanEqual

  /**
   * A material to update, from the Excel rows `lines`: its data becomes `after` (written only when it differs from `before`), then `adjustment`
   * corrects its stock; `changes` describe both, in Italian.
   */
  final case class PlannedUpdate(
      before: MaterialRecord,
      after: MaterialInfo,
      adjustment: Option[PlannedAdjustment],
      lines: List[Int],
      changes: List[String],
  ):
    def code: String = after.internalCode

    /** Whether the material data changes (an update is written). */
    def infoChanged: Boolean = after != before.info
  end PlannedUpdate

  /**
   * What the update writes and what it leaves out.
   *
   * @param updates
   *   The materials with differences, by first row.
   * @param unchanged
   *   The codes without differences, sorted.
   * @param unknown
   *   The codes no active material has, sorted.
   * @param ignored
   *   The codes (normalized, sorted) left out because of a problem of one of their rows.
   * @param problems
   *   Every problem of the file, sorted by row.
   */
  final case class UpdatePlan(
      updates: List[PlannedUpdate],
      unchanged: List[String],
      unknown: List[String],
      ignored: List[String],
      problems: List[Problem],
  )

  /** A material of the file once its rows are read: the data it gets and the stock it should have. */
  private final case class Draft(record: MaterialRecord, info: MaterialInfo, target: Option[SignedQuantity], lines: List[Int], label: String)

  /** An MPN new to the material `code`, named on Excel row `line`. */
  private final case class NewMpn(code: String, line: Int, supplierId: SupplierId, supplierName: String, mpnCode: String)

  /** A problem and the codes it ignores. */
  private type Attributed = (Set[String], Problem)

  /** The plan of `rows` against `context`: see [[MaterialBulkUpdate]]. */
  def plan(rows: List[ImportRow], context: UpdateContext): UpdatePlan =
    val coded = rows.map(row => required(row, Column.Code).map(code => row -> MaterialInfo.normalizedCode(code)))
    val codeProblems = coded.flatMap(problemsOf)
    val groups = coded
      .flatMap(_.toOption)
      .groupMap(_._2)(_._1)
      .toList
      .map((code, grouped) => (code, grouped.sortBy(_.line)))
      .sortBy(_._2.headOption.fold(0)(_.line))
    val active = context.materials.map(record => (record.info.internalCode: String) -> record).toMap
    val known = groups.flatMap((code, grouped) => active.get(code).map(record => (code, record, grouped)))
    val unknown = groups.map(_._1).filterNot(active.contains).sorted

    // The new MPNs of every row of a known code, also of a row with a problem elsewhere: fixing that problem must not reveal a new one.
    val newMpns = known.flatMap((code, record, grouped) =>
      grouped.flatMap(row =>
        rowMpn(row).toOption.flatten.toList.flatMap(mpn =>
          resolveSupplier(record, mpn, row.line, context).toOption
            .filter(supplierId => record.info.mpn(supplierId, mpn.code).isEmpty)
            .map(supplierId => NewMpn(code, row.line, supplierId, mpn.supplier, mpn.code)),
        ),
      ),
    )
    val drafts = known.map((code, record, grouped) => code -> draft(code, record, grouped, context))
    val draftProblems: List[Attributed] = drafts.flatMap((code, checked) => problemsOf(checked).map(Set(code) -> _))
    val rowProblems = draftProblems ++ sharedMpns(newMpns) ++ takenMpns(newMpns, context)
    val rejected = rowProblems.flatMap(_._1).toSet

    val decided = drafts.collect { case (code, checked) if !rejected.contains(code) => checked.toOption.map(code -> decide(_, context)) }.flatten
    val decisionProblems: List[Attributed] = decided.flatMap((code, checked) => problemsOf(checked).map(Set(code) -> _))
    val ignored = (rowProblems ++ decisionProblems).flatMap(_._1).toSet
    val outcomes = decided.flatMap((code, checked) => checked.toOption.filterNot(_ => ignored.contains(code)).map(code -> _))
    UpdatePlan(
      outcomes.flatMap(_._2),
      outcomes.collect { case (code, None) => code }.sorted,
      unknown,
      ignored.toList.sorted,
      (codeProblems ++ (rowProblems ++ decisionProblems).map(_._2)).distinct.sortBy(_.line),
    )
  end plan

  /**
   * The supplier of the MPN of a row of `record`: the supplier of the material's MPN with the same code and supplier name (deleted suppliers
   * included), otherwise the only active supplier with the name.
   */
  private def resolveSupplier(record: MaterialRecord, mpn: RowMpn, line: Int, context: UpdateContext): Checked[SupplierId] =
    val key = supplierKey(mpn.supplier)
    record.info.mpns.find(owned =>
      (owned.code: String) == mpn.code && supplierKey(supplierName(owned.supplierId, context.supplierNames)) == key,
    ) match
      case Some(owned) => owned.supplierId.validNec
      case None =>
        context.activeByKey.getOrElse(key, Nil) match
          case List(supplier) => supplier.id.validNec
          case Nil =>
            Problem(
              line,
              s"Riga $line, FORNITORE: il fornitore ${mpn.supplier} non è fra i fornitori attivi; crealo nell'anagrafica fornitori oppure correggi il nome",
            ).invalidNec
          case several =>
            Problem(
              line,
              s"Riga $line, FORNITORE: ci sono ${several.size} fornitori attivi di nome ${mpn.supplier}; rinominali in modo che il nome sia univoco",
            ).invalidNec
    end match
  end resolveSupplier

  /** How the template names supplier `id`: by the name it has, deleted or not; a supplier that cannot be read by its id. */
  private def supplierName(id: SupplierId, names: Map[SupplierId, String]): String = names.getOrElse(id, id.value.toString)

  /** The rows of an MPN new to more than one material of the file. */
  private def sharedMpns(newMpns: List[NewMpn]): List[Attributed] =
    newMpns
      .groupBy(mpn => (mpn.supplierId, mpn.mpnCode))
      .values
      .toList
      .flatMap { uses =>
        val materials = uses.sortBy(_.line).map(_.code).distinct
        uses.headOption.filter(_ => materials.sizeIs > 1).map { first =>
          val lines = uses.map(_.line).sorted
          materials.toSet -> Problem(
            lines.min,
            s"${linesLabel(lines)}: MPN ${first.mpnCode} di ${first.supplierName} indicato per più materiali (${materials.mkString(", ")})",
          )
        }
      }

  /** The rows naming an MPN another active material already has: an MPN belongs to one active material. */
  private def takenMpns(newMpns: List[NewMpn], context: UpdateContext): List[Attributed] =
    for
      use <- newMpns
      owner <- context.materials
        .find(other => (other.info.internalCode: String) != use.code && other.info.mpn(use.supplierId, use.mpnCode).isDefined)
        .toList
    yield Set(use.code) -> Problem(
      use.line,
      s"Riga ${use.line}, CODICE MPN: l'MPN ${use.mpnCode} di ${use.supplierName} è già usato dal materiale ${owner.info.internalCode}",
    )

  /** The material the rows of `code` describe: the stored one with the file's data and MPNs merged in. */
  private def draft(code: String, record: MaterialRecord, grouped: List[ImportRow], context: UpdateContext): Checked[Draft] =
    val lines = grouped.map(_.line)
    val first = lines.headOption.getOrElse(0)
    val label = s"${linesLabel(lines)} ($code)"
    def fail[A](message: String): Checked[A] = Problem(first, s"$label: $message").invalidNec
    def single[A](values: List[A], differ: String, shown: A => String): Checked[Option[A]] =
      values.distinct match
        case Nil => None.validNec
        case List(value) => Some(value).validNec
        case several => fail(s"$differ: ${several.map(shown).mkString(", ")}")

    grouped.traverse(row => (parseRow(row), quantity(row, Column.Stock)).tupled).andThen { parsed =>
      val rows = parsed.map(_._1)
      val unit = single(rows.map(_.unit), "UNITA' DI MISURA diverse", WarehouseHttpSupport.unitShortLabel)
      val price = single(rows.map(_.customerPrice), "PREZZO CLIENTE diversi", WarehouseHttpSupport.displayUnitPrice)
      val description = single(rows.flatMap(_.description), "DESCRIZIONE diverse", identity)
        .andThen(_.fold(fail[String]("DESCRIZIONE: il valore è obbligatorio"))(_.validNec))
      val materialType = rows.flatMap(_.materialType).groupBy(typeKey).keys.toList match
        case Nil => None.validNec
        case List(_) => rows.flatMap(_.materialType).headOption.validNec
        case _ => fail(s"TIPOLOGIA diverse: ${rows.flatMap(_.materialType).distinctBy(typeKey).mkString(", ")}")
      val notes = single(rows.flatMap(_.notes), "NOTE diverse", identity)
      val target = single(parsed.flatMap(_._2), "GIACENZA diverse", (stock: SignedQuantity) => WarehouseHttpSupport.displayQuantity(stock))
      (unit, price, description, materialType, notes, target, mergedMpns(code, record, rows, context)).tupled.andThen {
        case (Some(parsedUnit), Some(customerPrice), parsedDescription, parsedType, parsedNotes, parsedTarget, mpns) =>
          MaterialInfo
            .createMaterialInfo(record.info.id, code, parsedDescription, parsedType, parsedNotes, parsedUnit, customerPrice, mpns)
            .leftMap(_.map(error => Problem(first, s"$label: $error")))
            .map(Draft(record, _, parsedTarget, lines, label))
        case _ => fail("il materiale non ha righe")
      }
    }
  end draft

  /**
   * The MPNs of the material after the rows: the stored ones, each replaced by the row that names it (supplier description and expected cost), then
   * the new ones in row order. An MPN named on two rows of the material is a problem.
   */
  private def mergedMpns(code: String, record: MaterialRecord, rows: List[ParsedRow], context: UpdateContext): Checked[List[Mpn]] =
    rows
      .flatMap(row => row.mpn.map(row.line -> _))
      .traverse((line, mpn) =>
        resolveSupplier(record, mpn, line, context).andThen(supplierId =>
          Mpn
            .createMpn(mpn.code, supplierId, mpn.description, mpn.expectedUnitCost)
            .bimap(_.map(error => Problem(line, s"Riga $line: $error")), line -> _),
        ),
      )
      .andThen { listed =>
        val repeated = listed.groupBy((_, mpn) => (mpn.supplierId, mpn.code: String)).values.toList.filter(_.sizeIs > 1)
        NonEmptyChain
          .fromSeq(repeated.map { uses =>
            val lines = uses.map(_._1).sorted
            val mpnCode = uses.headOption.fold("")(_._2.code)
            Problem(lines.min, s"${linesLabel(lines)} ($code): l'MPN $mpnCode dello stesso fornitore compare su più righe")
          })
          .fold {
            val named = listed.map(_._2)
            def fromFile(owned: Mpn): Option[Mpn] =
              named.find(mpn => mpn.supplierId == owned.supplierId && (mpn.code: String) == (owned.code: String))
            val kept = record.info.mpns.map(owned => fromFile(owned).getOrElse(owned))
            (kept ++ named.filter(mpn => record.info.mpn(mpn.supplierId, mpn.code).isEmpty)).validNec[Problem]
          }(_.invalid)
      }

  /**
   * Dry-runs the update (when the data changes) and the adjustment (when GIACENZA differs from today's stock) on the stored state: `None` when there
   * is nothing to write.
   */
  private def decide(draft: Draft, context: UpdateContext): Checked[Option[PlannedUpdate]] =
    val record = draft.record
    val code: String = draft.info.internalCode
    def failed(prefix: String)(errors: NonEmptyChain[MaterialError]): Checked[Nothing] =
      NonEmptyChain
        .fromSeq(errors.toChain.toList.flatMap(materialProblem(_, draft.info)).distinct)
        .getOrElse(NonEmptyChain.one("decisione rifiutata"))
        .map(problem => Problem(draft.lines.headOption.getOrElse(0), s"${draft.label}: $prefix$problem"))
        .invalid
    val stored = MaterialAggregate.Active(record)
    val updated: Checked[MaterialAggregate] =
      if draft.info == record.info then stored.validNec
      else stored.update(draft.info, context.today).toEither.fold(failed(""), _.validNec)
    val current = record.ledger.snapshotAt(context.today).quantity
    val delta = draft.target.map(target => target -> SignedQuantity.saturating(target.value - current.value)).filter(_._2.value != 0L)
    updated
      .andThen(state =>
        delta.traverse((target, change) =>
          context.movementIds
            .get(code)
            .toValidNec(Problem(draft.lines.headOption.getOrElse(0), s"${draft.label}: manca l'identificativo della rettifica"))
            .andThen(movementId =>
              state
                .adjust(movementId, change, None, reason, context.today, context.today)
                .toEither
                .fold(failed("GIACENZA: "), _ => PlannedAdjustment(movementId, change, target).validNec),
            ),
        ),
      )
      .map(adjustment =>
        Option.when(draft.info != record.info || adjustment.isDefined)(
          PlannedUpdate(record, draft.info, adjustment, draft.lines, changes(record.info, draft.info, adjustment.map(current -> _), context)),
        ),
      )
  end decide

  // ---------------------------------------------------------------------------------------------------------------------------------------------
  // Changes
  // ---------------------------------------------------------------------------------------------------------------------------------------------

  /** The short name the template writes a unit with: one of [[MaterialImport.unitAliases]]. */
  def unitAlias(unit: UnitOfMeasure): String = unit match
    case UnitOfMeasure.Pieces => "pz"
    case UnitOfMeasure.LinearMeters => "mt"
    case UnitOfMeasure.SquareMeters => "mq"
    case UnitOfMeasure.Kilograms => "kg"
    case UnitOfMeasure.Packs => "cf"

  /** A price as the changes write it: Italian separators, 4 decimals (`10,5000 €`). */
  private def euro(value: UnitPrice): String = WarehouseHttpSupport.displayExactUnitPrice(value)

  private def quoted(value: String): String = s"«$value»"

  /** The change of an optional text field: set, cleared, or replaced. */
  private def optionalText(field: String, set: String, cleared: String)(before: Option[String], after: Option[String]): Option[String] =
    (before, after) match
      case (None, Some(value)) => Some(s"$field $set ${quoted(value)}")
      case (Some(_), None) => Some(s"$field $cleared")
      case (Some(old), Some(value)) if old != value => Some(s"$field ${quoted(old)} → ${quoted(value)}")
      case _ => None

  /** The Italian description of what changes from `before` to `after`, and of the stock adjustment (from the current stock). */
  private def changes(
      before: MaterialInfo,
      after: MaterialInfo,
      adjustment: Option[(SignedQuantity, PlannedAdjustment)],
      context: UpdateContext,
  ): List[String] =
    def named(id: SupplierId): String =
      context.supplierNames.get(id).orElse(context.suppliers.find(_.id == id).map(supplier => supplier.name: String)).getOrElse(id.value.toString)
    def cost(value: Option[UnitPrice]): String = value.fold("nessuno")(euro)
    def supplierText(value: Option[String]): String = value.fold("vuota")(quoted)
    val mpnChanges = after.mpns.flatMap { mpn =>
      val label = s"${mpn.code} (${named(mpn.supplierId)})"
      before.mpn(mpn.supplierId, mpn.code) match
        case None => List(s"MPN aggiunto $label")
        case Some(old) =>
          List(
            Option.when(old.description != mpn.description)(
              s"MPN $label: descrizione fornitore ${supplierText(old.description)} → ${supplierText(mpn.description)}",
            ),
            Option.when(old.expectedUnitCost != mpn.expectedUnitCost)(
              s"MPN $label: prezzo fornitore ${cost(old.expectedUnitCost)} → ${cost(mpn.expectedUnitCost)}",
            ),
          ).flatten
    }
    val stock = adjustment.map { (current, planned) =>
      val sign = if planned.delta.value > 0 then "+" else "−"
      s"Giacenza ${WarehouseHttpSupport.displayQuantity(current)} → ${WarehouseHttpSupport.displayQuantity(planned.target)} " +
        s"($sign${WarehouseHttpSupport.displayQuantity(planned.delta.abs.toSigned)})"
    }
    List(
      Option.when(before.unit != after.unit)(s"Unità di misura ${unitAlias(before.unit)} → ${unitAlias(after.unit)}"),
      Option.when((before.description: String) != (after.description: String))(
        s"Descrizione ${quoted(before.description)} → ${quoted(after.description)}",
      ),
      optionalText("Tipologia", "impostata", "svuotata")(before.materialType, after.materialType),
      Option.when(before.customerPrice != after.customerPrice)(s"Prezzo cliente ${euro(before.customerPrice)} → ${euro(after.customerPrice)}"),
      optionalText("Note", "impostate", "svuotate")(before.notes, after.notes),
    ).flatten ++ mpnChanges ++ stock.toList
  end changes

  // ---------------------------------------------------------------------------------------------------------------------------------------------
  // Template
  // ---------------------------------------------------------------------------------------------------------------------------------------------

  /** The name of the downloaded template: `aggiornamento-magazzino-YYYY-MM-DD.xlsx`. */
  def templateFileName(day: LocalDate): String = s"aggiornamento-magazzino-${WarehouseHttpSupport.formatDay(day)}.xlsx"

  private val widths: Map[Column, Double] = Map(
    Column.Code -> 18,
    Column.Measure -> 10,
    Column.Description -> 40,
    Column.Category -> 18,
    Column.CustomerPrice -> 16,
    Column.Notes -> 30,
    Column.Stock -> 12,
    Column.SupplierName -> 24,
    Column.PartNumber -> 20,
    Column.SupplierDescription -> 34,
    Column.SupplierPrice -> 16,
  )

  /**
   * The template of the active `materials` with their stock at the end of `today`, naming the suppliers of their MPNs from `supplierNames`: sheet
   * [[sheetName]] (one row per MPN, by internal code; a material without MPNs has one row with blank MPN columns), then the instructions.
   */
  def template(materials: List[MaterialRecord], supplierNames: Map[SupplierId, String], today: LocalDate): WarehouseExport.Workbook =
    import WarehouseExport.{ Cell, Sheet, text, quantityCell, unitCostCell }
    val rows = materials.sortBy(record => record.info.internalCode: String).flatMap { record =>
      val info = record.info
      val material = List(
        Cell.Text(info.internalCode),
        Cell.Text(unitAlias(info.unit)),
        Cell.Text(info.description),
        text(info.materialType.getOrElse("")),
        unitCostCell(info.customerPrice),
        text(info.notes.getOrElse("")),
        quantityCell(record.ledger.snapshotAt(today).quantity, info.unit),
      )
      val mpns = info.mpns.map(mpn =>
        List(
          Cell.Text(supplierName(mpn.supplierId, supplierNames)),
          Cell.Text(mpn.code),
          text(mpn.description.getOrElse("")),
          mpn.expectedUnitCost.fold(Cell.Blank)(unitCostCell),
        ),
      )
      (if mpns.isEmpty then List(List.fill(4)(Cell.Blank)) else mpns).map(material ++ _)
    }
    WarehouseExport.Workbook(
      List(
        Sheet(sheetName, columns.map(column => WarehouseExport.Column(column.header, widths.getOrElse(column, 16))), rows, None),
        Sheet(
          "Istruzioni",
          List(WarehouseExport.Column("Come aggiornare il magazzino con questo file", 140)),
          instructions(today).map(line => List(Cell.Text(line))),
          None,
        ),
      ),
    )
  end template

  private def instructions(today: LocalDate): List[String] = List(
    s"Modifica il foglio $sheetName e ricarica il file con \"Aggiorna da Excel\": prima di applicare vedrai l'anteprima di tutte le modifiche.",
    "Ogni riga è un MPN del materiale: i dati del materiale (UNITA' DI MISURA, DESCRIZIONE, TIPOLOGIA, PREZZO CLIENTE, NOTE, GIACENZA) sono ripetuti " +
      "su ogni riga e devono coincidere fra le righe dello stesso CODICE.",
    "CODICE identifica il materiale e non va cambiato: un codice che non è a magazzino viene segnalato e ignorato (per creare materiali usa " +
      "\"Carica da Excel\"). I materiali che non compaiono nel file restano invariati.",
    "DESCRIZIONE, UNITA' DI MISURA e PREZZO CLIENTE sono obbligatori; una cella vuota in TIPOLOGIA o NOTE svuota il campo.",
    "Unità di misura: pz, mt, mq, kg, cf. L'unità non si può cambiare se il materiale ha già movimenti di magazzino.",
    "I prezzi sono numeri: puoi usare le formule (ad esempio =E2*1,05 per aumentare un prezzo del 5%).",
    "GIACENZA è la quantità che il materiale deve avere oggi: se è diversa da quella attuale viene registrata una rettifica per la differenza " +
      s"(causale \"$reason\"). Una cella vuota lascia la giacenza invariata. In pz e cf la quantità deve essere intera.",
    "MPN: una riga con FORNITORE e CODICE MPN aggiunge l'MPN al materiale, oppure ne aggiorna DESCRIZIONE FORNITORE e PREZZO FORNITORE. " +
      "Gli MPN che non compaiono nel file restano. Un nuovo MPN richiede un fornitore attivo con quel nome (nessun fornitore viene creato).",
    "Un problema in una riga fa ignorare tutto il materiale; gli altri materiali vengono aggiornati.",
    s"Giacenze al ${WarehouseHttpSupport.displayDay(today)}: al caricamento la GIACENZA è confrontata con la giacenza di quel momento.",
  )
end MaterialBulkUpdate
