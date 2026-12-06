package org.uml2semantics

import com.typesafe.scalalogging.Logger
import org.uml2semantics.diagnostics.DiagnosticSeverity
import org.uml2semantics.inline.Code
import org.uml2semantics.model.PrefixNamespace
import scopt.OParser

import java.io.File

val builder = OParser.builder[InputParameters]
val argParser =
  import builder.*
  OParser.sequence(
    programName("uml2semantics"),
    opt[Option[File]]('c', "classes")
      .valueName("<tsv-classes-file>")
      .action((a, c) => c.copy(classesTsv = a))
      .validate(o =>
        if (o.exists(f => f.exists()) || o.isEmpty) success
        else failure(s"The file \"${o.get}\" does not exist.")
      )
      .text("A TSV file containing UML class information"),
    opt[Option[File]]('a', "attributes")
      .valueName("<tsv-attributes-file>")
      .action((a, c) => c.copy(attributesTsv = a))
      .validate(o =>
        if (o.exists(f => f.exists()) || o.isEmpty) success
        else failure(s"The file \"${o.get}\" does not exist.")
      )
      .text("A TSV file containing UML class attribute information"),
    opt[Option[File]]('e', "enumerations")
      .valueName("<tsv-enumerations-file>")
      .action((a, c) => c.copy(enumerationsTsv = a))
      .validate(o =>
        if (o.exists(f => f.exists()) || o.isEmpty) success
        else failure(s"The file \"${o.get}\" does not exist.")
      )
      .text("A TSV file containing UML enumerations"),
    opt[Option[File]]('n', "enumeration-values")
      .valueName("<tsv-enumeration-values-file>")
      .action((a, c) => c.copy(enumerationValuesTsv = a))
      .validate(o =>
        if (o.exists(f => f.exists()) || o.isEmpty) success
        else failure(s"The file \"${o.get}\" does not exist.")
      )
      .text("A TSV file containing UML enumeration values"),
    opt[String]('o', "output")
      .required()
      .valueName("<name>")
      .validate(name =>
        if (name.isEmpty || name.endsWith("/") || name.endsWith(File.separator))
          failure(s"Invalid value '$name' for --output. It must name the files to write, e.g. out/employer.")
        else success
      )
      .action((a, c) => c.copy(output = Some(a)))
      .text("The name of the files that will be written out, without an extension. The OWL ontology is " +
        "written to <name>.owl and the SHACL shapes graph to <name>-shape.ttl, so out/employer gives " +
        "out/employer.owl and out/employer-shape.ttl."),
    opt[Seq[String]]('g', "generate")
      .valueName("<owl>,<shacl>")
      .validate(values =>
        values.find(value => Output.fromString(value).isEmpty) match
          case Some(invalid) => failure(s"Invalid value '$invalid' for --generate. Valid values are " +
            s"${Output.validValues.mkString(" and ")}.")
          case None => success
      )
      .action((a, c) => c.copy(generate = a.flatMap(Output.fromString).toSet))
      .text("What to write, separated by commas: owl for the ontology, shacl for the SHACL shapes graph. " +
        "If not specified, both are written."),
    opt[String]('i', "ontologyIRI")
      .required()
      .withFallback(() => "https://uml2semantics.com/ontology")
      .valueName("<ontology-iri>")
      .action((a, c) => c.copy(ontologyIRI = a))
      .text("The IRI of the ontology, e.g.: https://example.com/ontology"),
    opt[Option[File]]('m', "xmi")
      .valueName("<xmi-file>")
      .action((a, c) => c.copy(xmiFile = a))
      .text("A file adhering to the XMI specification."),
    opt[String]('p', "ontologyPrefix").required()
      .withFallback(() => "uml2ont:https://uml2semantics.com/ontology/")
      .valueName("<ontology-prefix>")
      .action((a, c) => c.copy(ontologyPrefix = a))
      .text("The prefix to use with your ontology, e.g.: ex:https://example.com/ontology/"),
    opt[String]('s', "shapesPrefix")
      .valueName("<shapes-prefix>")
      .validate(prefix =>
        if (isPrefix(prefix)) success
        else failure(s"Invalid value '$prefix' for --shapesPrefix. It must be a name and an IRI with a " +
          "colon between them, e.g.: ex-shape:https://example.com/ontology/shapes/")
      )
      .action((a, c) => c.copy(shapesPrefix = Some(a)))
      .text("The prefix the shapes of the SHACL shapes graph are named under, e.g.: " +
        "ex-shape:https://example.com/ontology/shapes/. The shapes graph takes its IRI from it. If not " +
        "specified, it is made from the ontology prefix: -shape is added to the name and shapes to the " +
        "IRI, so ex:https://example.com/ontology/ gives ex-shape:https://example.com/ontology/shapes/."),
    opt[Seq[String]]('x', "prefixes")
      .withFallback(() => PrefixNamespace.predefinedPrefixNamespacesAsStrings())
      .valueName("<prefixname:prefix>,<prefixname:prefix>...")
      .action((a, c) => c.copy(prefixes = a))
      .text("A list of all the prefixes used in the UML class representation separated by commas."),
    opt[Unit]("no-owl-global-disjointness")
      .action((_, c) => c.copy(owlGlobalDisjointness = false))
      .text("Disables, in the ontology, the default behavior of making all classes that are not part of a " +
        "generalization set mutually disjoint. Use this when the model is not meant to assume that classes " +
        "denote disjoint sets at all; multiple inheritance alone does not need it, since classes that share " +
        "a subclass are left out of the global axiom anyway. It has no effect on the SHACL shapes graph, " +
        "which has --no-shacl-global-disjointness."),
    opt[Unit]("no-shacl-global-disjointness")
      .action((_, c) => c.copy(shaclGlobalDisjointness = false))
      .text("Disables, in the SHACL shapes graph, the default behavior of reporting a node that is an " +
        "instance of two classes that are not part of a generalization set. Use this when the data may type " +
        "a node by two unrelated classes of the model. It has no effect on the ontology, which has " +
        "--no-owl-global-disjointness."),
    opt[Unit]("no-enumeration-values")
      .action((_, c) => c.copy(generateEnumerationValues = false))
      .text("Leaves the values of enumerations out of the ontology: an enumeration is still a class, but " +
        "no individuals and no one-of are written for it. The values are still read. Use this when " +
        "reasoning over the ontology is too slow, since every one-of adds nominals that a reasoner has to " +
        "carry through all of its tests."),
    opt[String]("overrides")
      .valueName("<XMI> | <TSV>")
      .validate(o =>
        if (Set("XMI", "TSV").contains(o.toUpperCase)) success
        else failure(s"Invalid value '$o' for --overrides. Valid values are XMI and TSV.")
      )
      .action((a, c) => c.copy(overrides = a))
      .text("Indicates whether the XMI file should be used to override the TSV file or vice versa. " +
        "Use <XMI> to indicate that the XMI file should be used to override the TSV file " +
        "and <TSV> to indicate that the TSV file should be used to override the XMI file. " +
        "If not specified, the TSV file will be used to override the XMI file." +
        "This configuration only applies when both an XMI file and a TSV file are provided.")
  )


/**
 * Parses command line arguments and runs the translation, returning its result. Returns None when
 * the arguments themselves could not be parsed, in which case scopt has already reported why.
 *
 * Both the CLI and the test suite enter here, so tests exercise argument handling rather than
 * assuming it.
 */
def translateFromArguments(arguments: Seq[String]): Option[TranslationResult] =
  OParser.parse(argParser, arguments, InputParameters()).map(translate)

@main def uml2owl(arguments: String*): Unit =
  val logger = Logger[this.type]
  translateFromArguments(arguments) match
    case Some(result) =>
      result.diagnostics.foreach(diagnostic =>
        if diagnostic.severity == DiagnosticSeverity.Error then logger.error(diagnostic.toString)
        else logger.warn(diagnostic.toString))
    case None => logger.error(s"Could not parse the provided arguments. ${Code.sourceDetail}")
  logger.info("Done")