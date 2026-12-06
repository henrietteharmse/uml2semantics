package org.uml2semantics

import com.typesafe.scalalogging.Logger
import org.uml2semantics.Overrides.TSV
import org.uml2semantics.inline.Code
import org.uml2semantics.model.PrefixNamespace

import java.io.File

/**
 * What the command line asks for. `output` is the name the files are written under, without an
 * extension: `ontologyFileFor` and `shapesFileFor` make the name of each file from it.
 *
 * The default disjointness assumption has a switch for each file. `owlGlobalDisjointness` says
 * whether the ontology states it, `shaclGlobalDisjointness` whether the shapes graph does, and
 * neither says anything about the other file.
 *
 * `shapesPrefix` is the prefix every shape is named under, as `name:iri`. When it is not given,
 * `shapesPrefixFor` makes one from the ontology prefix.
 */
case class InputParameters(classesTsv: Option[File] = None,
                           attributesTsv: Option[File] = None,
                           enumerationsTsv: Option[File] = None,
                           enumerationValuesTsv: Option[File] = None,
                           xmiFile: Option[File] = None,
                           overrides: String = "TSV",
                           owlGlobalDisjointness: Boolean = true,
                           shaclGlobalDisjointness: Boolean = true,
                           generateEnumerationValues: Boolean = true,
                           output: Option[String] = None,
                           generate: Set[Output] = Set(Output.OWL, Output.SHACL),
                           ontologyIRI: String = "https://uml2semantics.com/ontology",
                           ontologyPrefix: String = "uml2ont:https://uml2semantics.com/ontology/",
                           shapesPrefix: Option[String] = None,
                           prefixes: Seq[String] = PrefixNamespace.predefinedPrefixNamespacesAsStrings())

/**
 * What a run writes. Specified in `docs/specs/shacl-shapes.md`; a later ShEx writer adds a case.
 */
enum Output:
  case OWL
  case SHACL

object Output:
  /** Reads a value of `-g`, case-insensitively. None when it names nothing the tool can write. */
  def fromString(value: String): Option[Output] =
    Output.values.find(_.toString.equalsIgnoreCase(value.trim))

  /** The values of `-g`, as the help text and the error for an invalid value spell them. */
  val validValues: Seq[String] = Output.values.toSeq.map(_.toString.toLowerCase)

enum Overrides:
  case TSV
  case XMI

object Overrides:
  private val logger = Logger[this.type]

  def apply(precedence: String): Overrides =
    logger.debug(s"precedence=$precedence, ${Code.source}")
    precedence.toUpperCase match
      case "XMI" => XMI
      case "TSV" => TSV
      case _ => throw new IllegalArgumentException(
        s"Invalid value '$precedence' for --overrides. Valid values are XMI and TSV.")

