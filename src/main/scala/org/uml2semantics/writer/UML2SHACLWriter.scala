package org.uml2semantics.writer

import com.typesafe.scalalogging.Logger
import org.apache.jena.rdf.model.{Model, ModelFactory}
import org.apache.jena.riot.{Lang, RDFDataMgr}
import org.uml2semantics.diagnostics.{Diagnostic, DiagnosticCode, Diagnostics}
import org.uml2semantics.model.{PrefixNamespace, UMLAttribute, UMLClass}

import java.io.{File, FileOutputStream}
import scala.util.{Failure, Success, Using}

/**
 * Writes the SHACL shapes graph of a UML class diagram, as specified in
 * `docs/specs/shacl-shapes.md`.
 *
 * Only the first layer of that specification is implemented: the graph is written to its file,
 * with its prefixes, and holds no shapes yet. `classes` and `attributes` are what the shapes will
 * be built from.
 */
class UML2SHACLWriter(shapesFile: File,
                      classes: Set[UMLClass],
                      attributes: Set[UMLAttribute],
                      prefixes: Set[PrefixNamespace]):

  private val logger = Logger("UML2SHACLWriter")
  private val diagnostics = new Diagnostics

  /**
   * Rule 2: the prefixes SHACL itself needs, then every prefix configured with -p or -x. They only
   * make the file readable. A configured prefix is declared last, so it wins a clash of names.
   */
  private def declarePrefixes(shapesGraph: Model): Unit =
    UML2SHACLWriter.vocabularyPrefixes.foreach((name, iri) => shapesGraph.setNsPrefix(name, iri))
    prefixes.foreach(prefix => shapesGraph.setNsPrefix(prefix.prefixName.name, prefix.prefixIRI.iri))

  /**
   * Builds the shapes graph and writes it to the shapes file as Turtle, returning everything that
   * went wrong. A file that cannot be written is reported, not thrown, as the OWL writer does.
   */
  def generateSHACL: Seq[Diagnostic] =
    logger.info("generateSHACL: Start")
    val shapesGraph = ModelFactory.createDefaultModel()
    declarePrefixes(shapesGraph)
    // Stand-in: the shapes of rules 4 to 32 are added here by the layers that follow.

    // The OWL API creates the directory of the ontology file, so the shapes file gets the same.
    Option(shapesFile.getParentFile).foreach(_.mkdirs())
    Using(new FileOutputStream(shapesFile))(RDFDataMgr.write(_, shapesGraph, Lang.TURTLE)) match
      case Success(_) =>
      case Failure(e) =>
        diagnostics.error(DiagnosticCode.ShapesGraphSaveFailed,
          s"Could not save the shapes graph to $shapesFile: ${e.getMessage}")
    logger.info("generateSHACL: Done")
    diagnostics.toSeq
  end generateSHACL

end UML2SHACLWriter

object UML2SHACLWriter:
  private val vocabularyPrefixes: Seq[(String, String)] = Seq(
    "sh" -> "http://www.w3.org/ns/shacl#",
    "rdf" -> "http://www.w3.org/1999/02/22-rdf-syntax-ns#",
    "rdfs" -> "http://www.w3.org/2000/01/rdf-schema#",
    "xsd" -> "http://www.w3.org/2001/XMLSchema#")
