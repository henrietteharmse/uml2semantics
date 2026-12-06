package org.uml2semantics.writer

import com.typesafe.scalalogging.Logger
import org.apache.jena.datatypes.xsd.XSDDatatype
import org.apache.jena.rdf.model.{Model, ModelFactory, RDFList, RDFNode, Resource}
import org.apache.jena.riot.{Lang, RDFDataMgr}
import org.apache.jena.shacl.vocabulary.SHACLM
import org.apache.jena.vocabulary.{OWL2, RDF, RDFS}
import org.uml2semantics.diagnostics.{Diagnostic, DiagnosticCode, Diagnostics}
import org.uml2semantics.model.*

import java.io.{File, FileOutputStream}
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Success, Using}

/**
 * Writes the SHACL shapes graph of a UML class diagram, as specified in
 * `docs/specs/shacl-shapes.md`. The rule numbers in the comments below are the rules of that
 * document.
 *
 * It writes the file, its name and its prefixes, a node shape for every class with a property
 * shape for each of its attributes, typed and counted, a node shape for every enumeration, the
 * hierarchy and the generalization sets, and the default disjointness assumption (rules 1 to 32).
 *
 * `shapesPrefix` is the prefix every shape is named under, and where the shapes graph takes its
 * IRI from. It is not one of `prefixes`, which are the prefixes of the model.
 *
 * `disjointClassifierIRIs` are the classifiers the default disjointness assumption covers, as
 * `DefaultDisjointness` worked them out for every writer. With --no-shacl-global-disjointness
 * there are none.
 */
class UML2SHACLWriter(shapesFile: File,
                      classes: Set[UMLClass],
                      attributes: Set[UMLAttribute],
                      enumerations: Set[UMLEnumeration],
                      prefixes: Set[PrefixNamespace],
                      shapesPrefix: PrefixNamespace,
                      disjointClassifierIRIs: Set[String] = Set.empty):

  private val logger = Logger("UML2SHACLWriter")
  private val diagnostics = new Diagnostics
  private val shapesGraph: Model = ModelFactory.createDefaultModel()

  /** Every IRI the model gives to a classifier. A shape may not take one of them (rule 8). */
  private val classifierIRIs: Set[String] = classes.map(_.getIRI) ++ enumerations.map(_.getIRI)

  /** The enumerations by their IRI, which is how the type of an attribute finds its enumeration. */
  private val enumerationsByIRI: Map[String, UMLEnumeration] =
    enumerations.map(umlEnumeration => umlEnumeration.getIRI -> umlEnumeration).toMap

  /**
   * The attributes of each class, by the IRI of the class. The IRI is the key because an attribute
   * records the identity its class had when the attribute was built, and the two may differ in
   * which halves they carry while still naming one class.
   */
  private val attributesByClassIRI: Map[String, Set[UMLAttribute]] =
    attributes.groupBy(_.attributeIdentity.classIdentity.getIRI)

  /** The children of each class, by the IRI of the class, over all of its generalization sets. */
  private val childIRIsByParentIRI: Map[String, Set[String]] =
    classes.toSeq.map(umlClass => umlClass.getIRI ->
        umlClass.children.setOfGeneralizationSets.flatMap(_.generalizationSet.map(_.getIRI)))
      .groupMapReduce((parentIRI, _) => parentIRI)((_, childIRIs) => childIRIs)(_ ++ _)

  /**
   * Rule 26: every class below the class at `classIRI`, at any depth. The class itself is not
   * one of them, also when a generalization cycle leads back to it.
   */
  private def descendantsOf(classIRI: String): Set[String] =
    val descendants = scala.collection.mutable.Set[String]()
    val pending = scala.collection.mutable.Stack[String]()
    pending.pushAll(childIRIsByParentIRI.getOrElse(classIRI, Set.empty))
    while pending.nonEmpty do
      val descendant = pending.pop()
      // A generalization cycle would otherwise loop forever; `add` reports whether this is new.
      if descendant != classIRI && descendants.add(descendant) then
        pending.pushAll(childIRIsByParentIRI.getOrElse(descendant, Set.empty))
    descendants.toSet

  /**
   * Rule 2: the prefixes SHACL itself needs, then every prefix configured with -p or -x, then the
   * shapes prefix. They only make the file readable. A later one wins a clash of names, so a
   * configured prefix wins over one of SHACL, and the shapes prefix over both.
   */
  private def declarePrefixes(): Unit =
    UML2SHACLWriter.vocabularyPrefixes.foreach((name, iri) => shapesGraph.setNsPrefix(name, iri))
    prefixes.foreach(prefix => shapesGraph.setNsPrefix(prefix.prefixName.name, prefix.prefixIRI.iri))
    shapesGraph.setNsPrefix(shapesPrefix.prefixName.name, shapesPrefix.prefixIRI.iri)

  /**
   * Rule 1: the shapes graph names itself, with the IRI of the shapes prefix less the `#` or `/`
   * it ends in. It imports nothing.
   */
  private def nameShapesGraph(): Unit =
    shapesGraph.createResource(shapesPrefix.prefixIRI.iri.replaceAll("[/#]+$", ""))
      .addProperty(RDF.`type`, OWL2.Ontology)

  /**
   * Rule 4: the shape of a classifier is named under the shapes prefix, by the name of the
   * classifier followed by `Shape`. A classifier given by a curie only is named by what follows
   * the prefix of the curie, so the shape of `foaf:Person` is `PersonShape`. The IRI of the
   * classifier plays no part, so that shape is not named in the namespace of the curie. A `/` goes
   * before the name when the IRI of the prefix ends in neither `#` nor `/`, as it does for the IRI
   * of a class.
   *
   * The label of a classifier is its name when it has one and its curie otherwise, and a name
   * holds no colon, so what follows the first colon of the label is the name in either case.
   */
  private def shapeIRIOf(classifier: LabeledIRI): String =
    val namespace = shapesPrefix.prefixIRI.iri
    val label = classifier.getLabel
    (if namespace.matches(".*[/#]$") then namespace else namespace + "/") +
      label.drop(label.indexOf(':') + 1) + UML2SHACLWriter.ShapeSuffix

  /**
   * Rule 8: the classifiers whose shapes would have one IRI between them, by that IRI, each with
   * its kind for the message. `foaf:Person` and `schema:Person`, both given by a curie only, are
   * two of them, and so are a class named `Person` and `foaf:Person`.
   */
  private val classifiersBySharedShapeIRI: Map[String, Seq[(String, LabeledIRI)]] =
    (classes.toSeq.map(umlClass => "class" -> (umlClass: LabeledIRI)) ++
      enumerations.toSeq.map(umlEnumeration => "enumeration" -> (umlEnumeration.identity: LabeledIRI)))
      .groupBy((_, classifier) => shapeIRIOf(classifier))
      .filter((_, classifiers) => classifiers.size > 1)

  /**
   * Rule 8: reports each IRI that the shapes of two or more classifiers would share, once. None of
   * those shapes is written, because which one to keep would be arbitrary.
   */
  private def reportSharedShapeIRIs(): Unit =
    classifiersBySharedShapeIRI.toSeq.sortBy((shapeIRI, _) => shapeIRI).foreach { (shapeIRI, classifiers) =>
      val names = classifiers.map((kind, classifier) => s"$kind ${classifier.getLabel}").sorted
      diagnostics.error(DiagnosticCode.ShapeIRIConflict,
        s"No shape was written for ${names.mkString(" and ")}. The shape of each would be <$shapeIRI>. " +
          s"Give one of them a name of its own beside its curie, and its shape is named by that.")
    }

  private def integer(n: Int) = shapesGraph.createTypedLiteral(n.toString, XSDDatatype.XSDinteger)

  /**
   * Rules 4, 5 and 8, for a class and for an enumeration alike: a node shape that targets the
   * classifier, labelled and described as the classifier is. `kind` says which of the two it is,
   * for the message.
   *
   * A shape whose IRI the model has already given to a classifier is not written (rule 8), and
   * there is then no shape to return. Writing it would make that classifier a shape of its own
   * instances, which nobody asked for. It takes a classifier in the namespace of the shapes, as
   * there is when the shapes prefix is the ontology prefix.
   *
   * Nor is a shape written whose IRI the shape of another classifier would have as well.
   * `reportSharedShapeIRIs` has reported it.
   */
  private def createNodeShape(classifier: LabeledIRI, kind: String, definition: Option[String]): Option[Resource] =
    val shapeIRI = shapeIRIOf(classifier)
    if classifiersBySharedShapeIRI.contains(shapeIRI) then None
    else if classifierIRIs.contains(shapeIRI) then
      diagnostics.error(DiagnosticCode.ShapeIRIConflict,
        s"No shape was written for $kind ${classifier.getLabel}. Its shape would be <$shapeIRI>, which is " +
          s"the IRI of a class or an enumeration of the model.")
      None
    else
      val nodeShape = shapesGraph.createResource(shapeIRI)
        .addProperty(RDF.`type`, SHACLM.NodeShape)
        .addProperty(SHACLM.targetClass, shapesGraph.createResource(classifier.getIRI))
        .addProperty(RDFS.label, classifier.getLabel)
      definition.filter(_.nonEmpty).foreach(nodeShape.addProperty(RDFS.comment, _))
      Some(nodeShape)

  /**
   * Rules 4 to 8: the shape of a class, with a property shape for each attribute of the class.
   *
   * Rule 26: the shape also targets every descendant of the class. An employee is then validated
   * against the shape of `Person` whether or not the data graph says that `Employee` is a subclass
   * of `Person`, which is where SHACL by itself would look for it.
   */
  private def createClassShape(umlClass: UMLClass): Unit =
    createNodeShape(umlClass, "class", umlClass.classDefinitionOption.map(_.definition)).foreach { nodeShape =>
      descendantsOf(umlClass.getIRI).toSeq.sorted.foreach(descendantIRI =>
        nodeShape.addProperty(SHACLM.targetClass, shapesGraph.createResource(descendantIRI)))
      // Rule 16: an attribute without a type gets no property shape, as it gets no property in the
      // ontology. The model reported it as `BlankAttributeType` when it was read.
      attributesByClassIRI.getOrElse(umlClass.getIRI, Set.empty).toSeq
        .filter(_.typeOfAttribute.isDefined).sortBy(_.getIRI)
        .foreach(umlAttribute => nodeShape.addProperty(SHACLM.property, createPropertyShape(umlAttribute)))
      constrainGeneralizationSets(nodeShape, umlClass)
    }

  /** A new shape that asks a node to be an instance of each of the classes at `classIRIs`. */
  private def instanceOf(classIRIs: String*): Resource =
    classIRIs.foldLeft(shapesGraph.createResource())((shape, classIRI) =>
      shape.addProperty(SHACLM.class_, shapesGraph.createResource(classIRI)))

  /** A new list with one shape per class, each asking for an instance of that class, in the order given. */
  private def instanceOfEach(classIRIs: Seq[String]): RDFList =
    shapesGraph.createList(classIRIs.map(instanceOf(_): RDFNode).iterator.asJava)

  /**
   * Rules 27 to 31: each generalization set of the class, written on the shape of the class, which
   * is the parent of the set. The children are taken in the order of their IRIs (rule 3).
   */
  private def constrainGeneralizationSets(nodeShape: Resource, umlClass: UMLClass): Unit =
    umlClass.children.setOfGeneralizationSets.toSeq
      .map(generalizationSet => generalizationSet -> generalizationSet.generalizationSet.toSeq.map(_.getIRI).distinct.sorted)
      .sortBy((_, childIRIs) => childIRIs.mkString(" "))
      .foreach { (generalizationSet, childIRIs) =>
        (generalizationSet.coveringConstraint, generalizationSet.disjointConstraint) match
          // Rule 31: an instance of the parent is an instance of the one child. Whether the set is
          // disjoint says nothing when there is one child.
          case (CoveringConstraint.Complete, _) if childIRIs.size == 1 =>
            nodeShape.addProperty(SHACLM.class_, shapesGraph.createResource(childIRIs.head))
          // Rule 27: an instance of the parent is an instance of exactly one child.
          case (CoveringConstraint.Complete, DisjointConstraint.Disjoint) =>
            nodeShape.addProperty(SHACLM.xone, instanceOfEach(childIRIs))
          // Rule 28: an instance of the parent is an instance of at least one child.
          case (CoveringConstraint.Complete, DisjointConstraint.Overlapping) =>
            nodeShape.addProperty(SHACLM.or, instanceOfEach(childIRIs))
          // Rule 29: no node is an instance of two children. A shape with two values for sh:class
          // asks for an instance of both, and sh:not turns that down, one pair at a time. One
          // child has no pair, so nothing is written for it (rule 31).
          case (CoveringConstraint.Incomplete, DisjointConstraint.Disjoint) =>
            childIRIs.combinations(2).foreach(pair => nodeShape.addProperty(SHACLM.not, instanceOf(pair*)))
          // Rule 30.
          case (CoveringConstraint.Incomplete, DisjointConstraint.Overlapping) =>
      }

  /**
   * Rule 32: the default disjointness assumption, as one shape without an IRI. It targets every
   * classifier the assumption covers, and asks a focus node to be an instance of exactly one of
   * them. A focus node is an instance of at least one, being a target, so this says that no node
   * is an instance of two. Fewer than two classifiers have nothing to be disjoint from.
   */
  private def createDefaultDisjointnessShape(): Unit =
    val classifierIRIs = disjointClassifierIRIs.toSeq.sorted
    if classifierIRIs.size > 1 then
      val nodeShape = shapesGraph.createResource().addProperty(RDF.`type`, SHACLM.NodeShape)
      classifierIRIs.foreach(classifierIRI =>
        nodeShape.addProperty(SHACLM.targetClass, shapesGraph.createResource(classifierIRI)))
      nodeShape.addProperty(SHACLM.xone, instanceOfEach(classifierIRIs))

  /**
   * Rules 22 to 24: the shape of an enumeration. A node that claims to be of the enumeration must
   * be one of its values, which is what the one-of of the ontology says. An enumeration without
   * values gets the shape and no list.
   */
  private def createEnumerationShape(umlEnumeration: UMLEnumeration): Unit =
    createNodeShape(umlEnumeration.identity, "enumeration", umlEnumeration.definition.map(_.definition))
      .foreach(nodeShape => valuesOf(umlEnumeration).foreach(nodeShape.addProperty(SHACLM.in, _)))

  /**
   * The values of an enumeration as a new `sh:in` list, or nothing for an enumeration without
   * values: an empty list would reject every value, which a diagram still being drafted does not
   * mean (rule 24). The list holds the IRIs only (rule 23), in their order (rule 3). Whether the
   * ontology is written with its values is not asked (rule 25).
   */
  private def valuesOf(umlEnumeration: UMLEnumeration): Option[RDFList] =
    val valueIRIs = umlEnumeration.values.toSeq.map(umlEnumeration.getValueIRI).distinct.sorted
    Option.when(valueIRIs.nonEmpty)(
      shapesGraph.createList(valueIRIs.map(shapesGraph.createResource(_): RDFNode).iterator.asJava))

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

  /** Rules 12 to 15, 17, 21 and 24: what the values of the attribute must be. */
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
      // Rule 21: one of the values, recognised by its IRI, so no sh:class is asked of it as well.
      // Rule 24: an enumeration without values has nothing to list, and is asked for as a class is.
      case Some(UMLEnumerationType(enumerationIdentity)) =>
        enumerationsByIRI.get(enumerationIdentity.getIRI).flatMap(valuesOf) match
          case Some(values) => propertyShape.addProperty(SHACLM.in, values)
          case None =>
            propertyShape.addProperty(SHACLM.class_, shapesGraph.createResource(enumerationIdentity.getIRI))
      // Rule 16 keeps an attribute without a type from getting a property shape at all.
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
    nameShapesGraph()
    reportSharedShapeIRIs()
    // In the order of their IRIs, so that a diagnostic of one run is the diagnostic of the next.
    classes.toSeq.sortBy(_.getIRI).foreach(createClassShape)
    enumerations.toSeq.sortBy(_.getIRI).foreach(createEnumerationShape)
    createDefaultDisjointnessShape()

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
    "xsd" -> "http://www.w3.org/2001/XMLSchema#",
    "owl" -> "http://www.w3.org/2002/07/owl#")
