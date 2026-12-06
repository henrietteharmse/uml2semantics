package org.uml2semantics

import com.typesafe.scalalogging.Logger
import org.uml2semantics.diagnostics.{Diagnostic, DiagnosticCode, DiagnosticSeverity, Diagnostics}
import org.uml2semantics.inline.Code
import org.uml2semantics.model.PrefixNamespace
import org.uml2semantics.model.cache.{AttributeCache, ClassCache, EnumerationCache}
import org.uml2semantics.reader.{ReaderHelper, TSVReader, XMIReader}
import org.uml2semantics.writer.{DefaultDisjointness, UML2OWLWriter, UML2SHACLWriter}

import java.io.File

/**
 * The outcome of one translation: the ontology file and the SHACL shapes file, each present when
 * it was written, and everything that could not be honoured along the way.
 */
case class TranslationResult(owlOntologyFile: Option[File],
                             diagnostics: Seq[Diagnostic],
                             shaclShapesFile: Option[File] = None):
  def errors: Seq[Diagnostic] = diagnostics.filter(_.severity == DiagnosticSeverity.Error)

  def warnings: Seq[Diagnostic] = diagnostics.filter(_.severity == DiagnosticSeverity.Warning)

  def hasErrors: Boolean = errors.nonEmpty

  def codes: Seq[DiagnosticCode] = diagnostics.map(_.code)

private val translationLogger = Logger("Translation")

/**
 * The ontology file for the name given with `-o`: `.owl` is added, so `out/employer` gives
 * `out/employer.owl`. Nothing is removed from the name, so a dot in it stays.
 */
def ontologyFileFor(output: String): File = new File(s"$output.owl")

/**
 * The SHACL shapes file for the name given with `-o`: `-shape.ttl` is added, so `out/employer`
 * gives `out/employer-shape.ttl`. Nothing is removed from the name, so a dot in it stays.
 */
def shapesFileFor(output: String): File = new File(s"$output-shape.ttl")

/**
 * The extension `output`, the name given with `-o`, ends in, when it is one of a file this tool
 * writes or wrote: `.owl`, `.rdf` or `.ttl`, in any case. Such a name was most likely meant as the
 * name of a file, as `-o` took it in earlier versions. Any other ending, as in `employer.v2`, is
 * taken to be part of the name.
 */
def extensionOf(output: String): Option[String] =
  Seq(".owl", ".rdf", ".ttl").find(extension => output.toLowerCase.endsWith(extension))
    .map(extension => output.takeRight(extension.length))

/** Whether `prefix` is written as a prefix is: a name and an IRI, neither empty, with a colon between them. */
def isPrefix(prefix: String): Boolean =
  prefix.split(":", 2) match
    case Array(name, iri) => name.nonEmpty && iri.nonEmpty
    case _ => false

/**
 * The shapes prefix for a run that was given none with `-s`, made from the ontology prefix:
 * `-shape` is added to its name, and `shapes` to its IRI as a last path segment. The IRI ends as
 * the ontology prefix ends, or in `/` when that ends in neither `#` nor `/`. So
 * `emp:http://example.com/employer#` gives `emp-shape:http://example.com/employer/shapes#`.
 */
def shapesPrefixFor(ontologyPrefix: String): String =
  val separator = ontologyPrefix.indexOf(':')
  val name = ontologyPrefix.take(separator)
  val iri = ontologyPrefix.drop(separator + 1)
  val ending = if iri.endsWith("#") then "#" else "/"
  s"$name-shape:${iri.replaceAll("[/#]+$", "")}/shapes$ending"

/**
 * Runs the translation described by `input`, returning what was produced and what went wrong.
 *
 * This is the seam the CLI and the test suite share: `uml2owl` is argument parsing and logging
 * on top of this function and nothing else. Diagnostics are returned rather than only logged,
 * because a caller that cannot see what was rejected cannot react to it — and neither can a test.
 */
def translate(input: InputParameters): TranslationResult =
  translationLogger.debug(s"input=$input at ${Code.source}")
  val diagnostics = new Diagnostics

  // Reported and not rejected: the name can be written, it is only unlikely to be the one meant.
  for output <- input.output; extension <- extensionOf(output) do
    val files = Seq(Output.OWL -> ontologyFileFor(output), Output.SHACL -> shapesFileFor(output))
      .collect { case (kind, file) if input.generate.contains(kind) => file.getPath }
    val name = output.dropRight(extension.length)
    diagnostics.warn(DiagnosticCode.OutputNameHasExtension,
      s"The name given with --output, $output, ends in $extension. --output takes the name of the files " +
        s"without an extension, so ${files.mkString(" and ")} ${if files.size == 1 then "is" else "are"} " +
        s"written. Use --output $name for ${ontologyFileFor(name).getPath} and ${shapesFileFor(name).getPath}.")

  PrefixNamespace.cachePrefixes(input.prefixes)
  PrefixNamespace.cachePrefix(input.ontologyPrefix)

  val hasTsvInput = input.classesTsv.isDefined || input.attributesTsv.isDefined ||
    input.enumerationsTsv.isDefined || input.enumerationValuesTsv.isDefined
  val hasXmiInput = input.xmiFile.isDefined

  // The overriding source is parsed last, so its values win during cache enrichment.
  (hasTsvInput, hasXmiInput) match
    case (true, false) =>
      translationLogger.info("Processing TSV input files")
      diagnostics.addAll(TSVReader.parseUMLClassDiagram(input))

    case (false, true) =>
      translationLogger.info("Processing XMI input file")
      diagnostics.addAll(XMIReader.parseUMLClassDiagram(input))

    case (true, true) =>
      Overrides(input.overrides) match
        case Overrides.XMI =>
          translationLogger.info("Processing TSV input files first, then XMI will override")
          diagnostics.addAll(TSVReader.parseUMLClassDiagram(input))
          diagnostics.addAll(XMIReader.parseUMLClassDiagram(input))
        case Overrides.TSV =>
          translationLogger.info("Processing XMI input file first, then TSV will override")
          diagnostics.addAll(XMIReader.parseUMLClassDiagram(input))
          diagnostics.addAll(TSVReader.parseUMLClassDiagram(input))

    case (false, false) =>
      diagnostics.error(DiagnosticCode.NoInputSupplied,
        "No input files specified. Provide either TSV files (-c, -a, -e, -n) or an XMI file (-m).")

  // Judged here and not by a reader, because one source may declare an enumeration and the other
  // give it its values.
  ReaderHelper.reportEnumerationsWithoutValues(diagnostics)
  // Judged here for the same reason, and because it is said once, for both files.
  ReaderHelper.reportCompleteGeneralizationSetsWithOneChild(diagnostics)

  // The default disjointness assumption is worked out once, for both files, so that they state it
  // about the same classifiers. Each file has a switch of its own for leaving it out. A classifier
  // that had to be left out of the assumption is reported once, and only when a file that is
  // written states the assumption: otherwise nothing that was written was relaxed.
  val defaultDisjointness = DefaultDisjointness.of(ClassCache.getClasses, EnumerationCache.getEnumerations)
  val ontologyStatesDisjointness = input.generate.contains(Output.OWL) && input.owlGlobalDisjointness
  val shapesStateDisjointness = input.generate.contains(Output.SHACL) && input.shaclGlobalDisjointness
  if input.output.isDefined && (ontologyStatesDisjointness || shapesStateDisjointness) then
    diagnostics.addAll(defaultDisjointness.relaxations)

  def classifiersDisjointIn(fileStatesDisjointness: Boolean): Set[String] =
    if fileStatesDisjointness then defaultDisjointness.classifierIRIs else Set.empty

  // Each file is named from -o alone, so neither depends on the other being written. One file
  // failing to be written does not stop the other.
  val writtenFile = input.output.filter(_ => input.generate.contains(Output.OWL)).flatMap { output =>
    val owlOntologyFile = ontologyFileFor(output)
    val owlWriter = new UML2OWLWriter(input.ontologyIRI,
      owlOntologyFile,
      ClassCache.getClasses,
      AttributeCache.getAttributes,
      EnumerationCache.getEnumerations,
      classifiersDisjointIn(ontologyStatesDisjointness),
      input.generateEnumerationValues)
    val writerDiagnostics = owlWriter.generateOWL
    diagnostics.addAll(writerDiagnostics)
    Option.when(!writerDiagnostics.exists(_.code == DiagnosticCode.OntologySaveFailed))(owlOntologyFile)
  }

  val writtenShapesFile = input.output.filter(_ => input.generate.contains(Output.SHACL)).flatMap {
    output =>
      val shapesFile = shapesFileFor(output)
      val shaclWriter = new UML2SHACLWriter(shapesFile,
        ClassCache.getClasses,
        AttributeCache.getAttributes,
        EnumerationCache.getEnumerations,
        PrefixNamespace.getPrefixNamespaces,
        // Not cached with the prefixes of the model: it decides no IRI there, and a name it shares
        // with one of them must not take that one's place.
        PrefixNamespace(input.shapesPrefix.getOrElse(shapesPrefixFor(input.ontologyPrefix))),
        classifiersDisjointIn(shapesStateDisjointness))
      val writerDiagnostics = shaclWriter.generateSHACL
      diagnostics.addAll(writerDiagnostics)
      Option.when(!writerDiagnostics.exists(_.code == DiagnosticCode.ShapesGraphSaveFailed))(shapesFile)
  }

  TranslationResult(writtenFile, diagnostics.toSeq, writtenShapesFile)
