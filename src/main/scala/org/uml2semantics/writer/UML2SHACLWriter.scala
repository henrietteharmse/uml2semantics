package org.uml2semantics.writer

import com.typesafe.scalalogging.Logger
import org.apache.jena.datatypes.xsd.XSDDatatype
import org.apache.jena.rdf.model.{Model, ModelFactory, Resource}
import org.apache.jena.riot.{Lang, RDFDataMgr}
import org.apache.jena.shacl.vocabulary.SHACLM
import org.apache.jena.vocabulary.{RDF, RDFS}
import org.uml2semantics.diagnostics.{Diagnostic, DiagnosticCode, Diagnostics}
import org.uml2semantics.model.*

import java.io.{File, FileOutputStream}
import scala.util.{Failure, Success, Using}

/**
 * Writes the SHACL shapes graph of a UML class diagram, as specified in
 * `docs/specs/shacl-shapes.md`. The rule numbers in the comments below are the rules of that
 * document.
 *
 * Implemented so far: the file and its prefixes, and a node shape for every class with a property
 * shape for each of its attributes, typed and counted (rules 1 to 20). Still to come: enumerations
 * (rules 21 to 25), and generalization and default disjointness (rules 26 to 32). `enumerations`
 * is only used to know which IRIs are taken (rule 8) until then.
 */
class UML2SHACLWriter(shapesFile: File,
                      classes: Set[UMLClass],
                      attributes: Set[UMLAttribute],
                      enumerations: Set[UMLEnumeration],
                      prefixes: Set[PrefixNamespace]):

  private val logger = Logger("UML2SHACLWriter")
  private val diagnostics = new Diagnostics
  private val shapesGraph: Model = ModelFactory.createDefaultModel()

  /** Every IRI the model gives to a classifier. A shape may not take one of them (rule 8). */
  private val classifierIRIs: Set[String] = classes.map(_.getIRI) ++ enumerations.map(_.getIRI)

  /**
   * The attributes of each class, by the IRI of the class. The IRI is the key because an attribute
   * records the identity its class had when the attribute was built, and the two may differ in
   * which halves they carry while still naming one class.
   */
  private val attributesByClassIRI: Map[String, Set[UMLAttribute]] =
    attributes.groupBy(_.attributeIdentity.classIdentity.getIRI)

  /**
   * Rule 2: the prefixes SHACL itself needs, then every prefix configured with -p or -x. They only
   * make the file readable. A configured prefix is declared last, so it wins a clash of names.
   */
  private def declarePrefixes(): Unit =
    UML2SHACLWriter.vocabularyPrefixes.foreach((name, iri) => shapesGraph.setNsPrefix(name, iri))
    prefixes.foreach(prefix => shapesGraph.setNsPrefix(prefix.prefixName.name, prefix.prefixIRI.iri))

  /** Rule 4: the shape of a classifier is named after it, as `ex:PersonShape` is after `ex:Person`. */
  private def shapeIRIOf(classifier: LabeledIRI): String = classifier.getIRI + UML2SHACLWriter.ShapeSuffix

  private def integer(n: Int) = shapesGraph.createTypedLiteral(n.toString, XSDDatatype.XSDinteger)

  /**
   * Rules 4 to 8: a node shape that targets the class, labelled and described as the class is, with
   * a property shape for each attribute of the class.
   *
   * A shape whose IRI the model has already given to a classifier is not written (rule 8). Writing
   * it would make that classifier a shape of its own instances, which nobody asked for.
   */
  private def createNodeShape(umlClass: UMLClass): Unit =
    val shapeIRI = shapeIRIOf(umlClass)
    if classifierIRIs.contains(shapeIRI) then
      diagnostics.error(DiagnosticCode.ShapeIRIConflict,
        s"No shape was written for class ${umlClass.getLabel}. Its shape would be <$shapeIRI>, which is " +
          s"the IRI of a class or an enumeration of the model.")
    else
      val nodeShape = shapesGraph.createResource(shapeIRI)
        .addProperty(RDF.`type`, SHACLM.NodeShape)
        .addProperty(SHACLM.targetClass, shapesGraph.createResource(umlClass.getIRI))
        .addProperty(RDFS.label, umlClass.getLabel)
      umlClass.classDefinitionOption.map(_.definition).filter(_.nonEmpty)
        .foreach(nodeShape.addProperty(RDFS.comment, _))
      attributesByClassIRI.getOrElse(umlClass.getIRI, Set.empty).toSeq.sortBy(_.getIRI)
        .foreach(umlAttribute => nodeShape.addProperty(SHACLM.property, createPropertyShape(umlAttribute)))

  /**
   * Rules 9 to 11: a blank node with the attribute as its path, named and described as the
   * attribute is. Each call makes a new one, so two classes with an attribute of the same IRI each
   * get a property shape of their own.
   */
  private def createPropertyShape(umlAttribute: UMLAttribute): Resource =
    val propertyShape = shapesGraph.createResource()
      .addProperty(SHACLM.path, shapesGraph.createResource(umlAttribute.getIRI))
      .addProperty(SHACLM.name, umlAttribute.getLabel)
    umlAttribute.definition.map(_.definition).filter(_.nonEmpty)
      .foreach(propertyShape.addProperty(SHACLM.description, _))
    constrainType(propertyShape, umlAttribute)
    constrainCount(propertyShape, umlAttribute)
    propertyShape

  /** Rules 12 to 17: what the values of the attribute must be. */
  private def constrainType(propertyShape: Resource, umlAttribute: UMLAttribute): Unit =
    umlAttribute.typeOfAttribute match
      // Rule 13. No literal has the datatype rdfs:Literal, so sh:datatype would reject every value.
      case Some(UMLXMLDataType(SupportedDataType.`rdfs:Literal`)) =>
        propertyShape.addProperty(SHACLM.nodeKind, SHACLM.Literal)
      case Some(UMLXMLDataType(dataType)) =>
        propertyShape.addProperty(SHACLM.datatype, shapesGraph.createResource(SupportedDataType.getIRI(dataType)))
      case Some(UMLClassType(umlClass)) =>
        propertyShape.addProperty(SHACLM.class_, shapesGraph.createResource(umlClass.getIRI))
      case Some(CurieBasedUMLClassAttributeType(curie)) =>
        propertyShape.addProperty(SHACLM.class_, shapesGraph.createResource(curie.getIRI))
      // Stand-in: rule 21 gives an attribute typed by an enumeration its sh:in. Until enumerations
      // are written, such an attribute is counted and its values are left alone.
      case Some(UMLEnumerationType(_)) =>
      // Rule 16.
      case None =>

  /**
   * Rules 18 to 20: a min above zero and a max that is a number. A min of zero and a max of `*`
   * are always satisfied and are not written. A multiplicity the model could not use arrives here
   * as [0,*], already reported, and so writes nothing.
   */
  private def constrainCount(propertyShape: Resource, umlAttribute: UMLAttribute): Unit =
    umlAttribute.multiplicity.min match
      case UMLNonNegativeCardinality(min) if min > 0 => propertyShape.addProperty(SHACLM.minCount, integer(min))
      case _ =>
    umlAttribute.multiplicity.max match
      case UMLNonNegativeCardinality(max) => propertyShape.addProperty(SHACLM.maxCount, integer(max))
      case UMLInfiniteCardinality(_) =>

  /**
   * Builds the shapes graph and writes it to the shapes file as Turtle, returning everything that
   * went wrong. A file that cannot be written is reported, not thrown, as the OWL writer does.
   */
  def generateSHACL: Seq[Diagnostic] =
    logger.info("generateSHACL: Start")
    declarePrefixes()
    // In the order of their IRIs, so that a diagnostic of one run is the diagnostic of the next.
    classes.toSeq.sortBy(_.getIRI).foreach(createNodeShape)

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
  private val ShapeSuffix = "Shape"

  private val vocabularyPrefixes: Seq[(String, String)] = Seq(
    "sh" -> "http://www.w3.org/ns/shacl#",
    "rdf" -> "http://www.w3.org/1999/02/22-rdf-syntax-ns#",
    "rdfs" -> "http://www.w3.org/2000/01/rdf-schema#",
    "xsd" -> "http://www.w3.org/2001/XMLSchema#")
