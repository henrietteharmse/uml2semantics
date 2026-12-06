package org.uml2semantics.writer

import com.typesafe.scalalogging.Logger
import org.semanticweb.owlapi.apibinding.OWLManager
import org.semanticweb.owlapi.formats.RDFXMLDocumentFormat
import org.semanticweb.owlapi.model.*
import org.semanticweb.owlapi.model.parameters.ChangeApplied
import org.semanticweb.owlapi.model.parameters.ChangeApplied.UNSUCCESSFULLY
import org.uml2semantics.diagnostics.{Diagnostic, DiagnosticCode, Diagnostics}
import org.uml2semantics.inline.Code
import org.uml2semantics.model.*
import org.uml2semantics.model.SupportedDataType.getIRI

import java.io.File
import scala.collection.mutable.{ArrayBuffer, ListBuffer}
import scala.collection.{immutable, mutable}
import scala.jdk.CollectionConverters.*

class UML2OWLWriter(ontologyIRI: String,
                    owlOntologyFile: File,
                    classes: Set[UMLClass],
                    attributes: Set[UMLAttribute],
                    enumerations: Set[UMLEnumeration],
                    disjointClassifierIRIs: Set[String] = Set.empty,
                    generateEnumerationValues: Boolean = true):

  private val logger = Logger("UML2OWLWriter")
  private val diagnostics = new Diagnostics
  private val manager = OWLManager.createOWLOntologyManager
  private val ontology = manager.createOntology(IRI.create(ontologyIRI))
  private val dataFactory = manager.getOWLDataFactory

  /**
   * Creates an OWLClass for a UMLClass and annotates it with definition and label.
   * It also creates all children of this class.
   *
   *
   * @param umlClass
   * @param errorMessages
   * @return
   */
  private def createAndAnnotateOWLClass(umlClass: UMLClass,
                                        errorMessages: mutable.Buffer[String]): OWLClass =
    logger.trace(s"createAndAnnotateOWLClass: umlClass=$umlClass, errorMessages=$errorMessages ${Code.source}")
    val owlClass = createOWLClass(umlClass.classIdentity, errorMessages)

    umlClass.children.setOfGeneralizationSets.foreach { generalizationSet =>
      (generalizationSet.coveringConstraint, generalizationSet.disjointConstraint) match
        case (CoveringConstraint.Complete, DisjointConstraint.Disjoint) =>
          createCompleteDisjointChildren(owlClass, generalizationSet, errorMessages)
        case (CoveringConstraint.Complete, DisjointConstraint.Overlapping) =>
          createCompleteOverlappingChildren(owlClass, generalizationSet, errorMessages)
        case (CoveringConstraint.Incomplete, DisjointConstraint.Disjoint) =>
          createIncompleteDisjointChildren(owlClass, generalizationSet, errorMessages)
        case (CoveringConstraint.Incomplete, DisjointConstraint.Overlapping) =>
          createIncompleteOverlappingChildren(owlClass, generalizationSet, errorMessages)
    }

    umlClass.classDefinitionOption.foreach(classDefinition =>
      createDefinitionAnnotation(owlClass, classDefinition.definition, errorMessages))
    createLabelAnnotation(owlClass, umlClass.classIdentity.getLabel, errorMessages)
    logger.trace(s"createAndAnnotateOWLClass: Done. ${Code.source}")
    owlClass

  private def createAndAnnotateOWLAttribute(umlAttribute: UMLAttribute,
                                    errorMessages: mutable.Buffer[String]): mutable.Buffer[String] =

    logger.trace(s"createAndAnnotateOWLAttribute: umlAttribute=$umlAttribute, errorMessages=$errorMessages ${Code.source}")
    val owlClass = dataFactory.getOWLClass(umlAttribute.attributeIdentity.classIdentity.getIRI)
    // An attribute without a type is left out of the ontology. Nothing in the diagram says whether
    // it is an object property or a data property, and OWL has no property that is neither. With
    // the property go its domain and the restriction its multiplicity would put on the class. The
    // model reported it as `BlankAttributeType` when it was read.
    umlAttribute.typeOfAttribute.foreach { attributeType =>
      val owlProperty = attributeType match
        case UMLXMLDataType(attributeType) =>
          createDataProperty(umlAttribute, owlClass, attributeType, errorMessages)
        case CurieBasedUMLClassAttributeType(attributeType) =>
          createObjectProperty(umlAttribute, owlClass, attributeType, errorMessages)
        case UMLClassType(attributeType) =>
          createObjectProperty(umlAttribute, owlClass, attributeType, errorMessages)
        // An enumeration is translated to a class, so an attribute typed by one ranges over that class.
        case UMLEnumerationType(attributeType) =>
          createObjectProperty(umlAttribute, owlClass, attributeType, errorMessages)

      umlAttribute.definition.foreach(attributeDefinition =>
        createDefinitionAnnotation(owlProperty, attributeDefinition.definition, errorMessages))
      createLabelAnnotation(owlProperty, umlAttribute.getLabel, errorMessages)
    }
    errorMessages


  private def createDataProperty(umlAttribute: UMLAttribute, domain: OWLClass, attributeType: SupportedDataType,
                                 errorMessages: mutable.Buffer[String]): OWLDataProperty =

    val owlDataProperty = dataFactory.getOWLDataProperty(umlAttribute.getIRI)
    val owlDataPropertyDomainAxiom = dataFactory.getOWLDataPropertyDomainAxiom(owlDataProperty, domain)
    if manager.addAxiom(ontology, owlDataPropertyDomainAxiom) == UNSUCCESSFULLY then
      errorMessages += s"Could not create domain axiom for $owlDataProperty with domain=$domain"
    val dataType: OWLDatatype = dataFactory.getOWLDatatype(IRI.create(getIRI(attributeType)))
    val owlDataPropertyRangeAxiom = dataFactory.getOWLDataPropertyRangeAxiom(owlDataProperty, dataType)
    if manager.addAxiom(ontology, owlDataPropertyRangeAxiom) == UNSUCCESSFULLY then
      errorMessages += s"Could not create range axiom for $owlDataProperty with range=$dataType"
    createDataExistentialRestrictions(umlAttribute, domain,  owlDataProperty, dataType, errorMessages)
    owlDataProperty

  /** An object property ranging over the class at the IRI of `attributeType`. */
  private def createObjectProperty(umlAttribute: UMLAttribute, domain: OWLClass, attributeType: LabeledIRI,
                                   errorMessages: mutable.Buffer[String]): OWLObjectProperty =
    val owlObjectProperty = dataFactory.getOWLObjectProperty(umlAttribute.getIRI)
    val owlObjectPropertyDomainAxiom = dataFactory.getOWLObjectPropertyDomainAxiom(owlObjectProperty, domain)
    if manager.addAxiom(ontology, owlObjectPropertyDomainAxiom) == UNSUCCESSFULLY then
      errorMessages += s"Could not create domain axiom for $owlObjectProperty with domain=$domain"
    val owlRange: OWLClass = dataFactory.getOWLClass(attributeType.getIRI)
    val owlObjectPropertyRangeAxiom = dataFactory.getOWLObjectPropertyRangeAxiom(owlObjectProperty, owlRange)
    if manager.addAxiom(ontology, owlObjectPropertyRangeAxiom) == UNSUCCESSFULLY then
      errorMessages += s"Could not create range axiom for $owlObjectProperty with range=$owlRange"
    createObjectExistentialRestrictions(umlAttribute, domain, owlObjectProperty, errorMessages)
    owlObjectProperty

  private def createObjectExistentialRestrictions(umlAttribute: UMLAttribute, domain: OWLClass,
                                                  owlObjectProperty: OWLObjectProperty,
                                                  errorMessages: mutable.Buffer[String]): mutable.Buffer[String] =

    umlAttribute.multiplicity match
      case UMLMultiplicity(UMLNonNegativeCardinality(minCardinality), UMLNonNegativeCardinality(maxCardinality)) =>
        logger.trace(s"minCardinality=$minCardinality ${Code.source}")
        val axiom = (minCardinality, maxCardinality) match
          case (min, max) if min == max && min != 0 =>
            dataFactory.getOWLSubClassOfAxiom(domain,
              dataFactory.getOWLObjectExactCardinality(max, owlObjectProperty,
                dataFactory.getOWLClass(dataFactory.getOWLThing)))
          case (min, max) if min > 0 =>
            dataFactory.getOWLSubClassOfAxiom(domain, dataFactory.getOWLObjectIntersectionOf(
              dataFactory.getOWLObjectMinCardinality(min, owlObjectProperty, dataFactory.getOWLClass(dataFactory.getOWLThing)),
              dataFactory.getOWLObjectMaxCardinality(max, owlObjectProperty, dataFactory.getOWLClass(dataFactory.getOWLThing))))
          case (_, max) =>
            dataFactory.getOWLSubClassOfAxiom(domain,
              dataFactory.getOWLObjectMaxCardinality(max, owlObjectProperty,
                dataFactory.getOWLClass(dataFactory.getOWLThing)))
        if manager.addAxiom(ontology, axiom) == UNSUCCESSFULLY then
          errorMessages += s"Could not add subclass axiom representing cardinalities [$minCardinality, $maxCardinality] " +
            s"for ${umlAttribute.attributeIdentity.getLabel}"
      case UMLMultiplicity(UMLNonNegativeCardinality(minCardinality), UMLInfiniteCardinality(_)) if minCardinality > 0 =>
        val axiom = dataFactory.getOWLSubClassOfAxiom(domain,
          dataFactory.getOWLObjectMinCardinality(minCardinality, owlObjectProperty,
            dataFactory.getOWLClass(dataFactory.getOWLThing)))
        if manager.addAxiom(ontology, axiom) == UNSUCCESSFULLY then
          errorMessages += s"Could not add subclass axiom representing cardinalities for [$minCardinality, *] " +
            s"${umlAttribute.attributeIdentity.getLabel}"
      // Unreachable: the model rejects an unbounded min and substitutes [0,*], and UMLMultiplicity's
      // constructor is private so nothing can build one behind its back. Kept because the compiler
      // cannot prove that, and reported rather than ignored: if this ever does arrive, the ontology
      // would otherwise be silently weaker than the model, with nothing to say why.
      case UMLMultiplicity(UMLInfiniteCardinality(_), UMLNonNegativeCardinality(maxCardinality)) =>
        diagnostics.error(DiagnosticCode.UnboundedMinMultiplicity,
          s"Reached the writer with multiplicity [*, $maxCardinality] on attribute " +
            s"${umlAttribute.attributeIdentity.getLabel}, which the model should have rejected. No " +
            s"cardinality restriction was asserted.")
      case UMLMultiplicity(UMLNonNegativeCardinality(_), UMLInfiniteCardinality(_)) =>
      case UMLMultiplicity(UMLInfiniteCardinality(_), UMLInfiniteCardinality(_)) =>
    errorMessages


  private def createDataExistentialRestrictions(umlAttribute: UMLAttribute, domain: OWLClass,
                                                owlDataProperty: OWLDataProperty,
                                                dataType: OWLDatatype,
                                                errorMessages: mutable.Buffer[String]): mutable.Buffer[String] =

    umlAttribute.multiplicity match
      case UMLMultiplicity(UMLNonNegativeCardinality(minCardinality), UMLNonNegativeCardinality(maxCardinality)) =>
        logger.trace(s"minCardinality=$minCardinality ${Code.source}")
        val axiom = (minCardinality, maxCardinality) match
          case (min, max) if min == max && min != 0 =>
            dataFactory.getOWLSubClassOfAxiom(domain,
              dataFactory.getOWLDataExactCardinality(max, owlDataProperty, dataType))
          case (min, max) if min > 0 =>
            dataFactory.getOWLSubClassOfAxiom(domain, dataFactory.getOWLObjectIntersectionOf(
              dataFactory.getOWLDataMinCardinality(min, owlDataProperty, dataType),
              dataFactory.getOWLDataMaxCardinality(max, owlDataProperty, dataType)))
          case (_, max) =>
            dataFactory.getOWLSubClassOfAxiom(domain,
              dataFactory.getOWLDataMaxCardinality(max, owlDataProperty, dataType))
        if manager.addAxiom(ontology, axiom) == UNSUCCESSFULLY then
          errorMessages += s"Could not add subclass axiom representing cardinalities [$minCardinality, $maxCardinality] " +
            s"for ${umlAttribute.attributeIdentity.getLabel}"
      case UMLMultiplicity(UMLNonNegativeCardinality(minCardinality), UMLInfiniteCardinality(_)) if minCardinality > 0 =>
        val axiom = dataFactory.getOWLSubClassOfAxiom(domain,
          dataFactory.getOWLDataMinCardinality(minCardinality, owlDataProperty, dataType))
        if manager.addAxiom(ontology, axiom) == UNSUCCESSFULLY then
          errorMessages += s"Could not add subclass axiom representing cardinalities for [$minCardinality, *] " +
            s"${umlAttribute.attributeIdentity.getLabel}"
      // Unreachable: the model rejects an unbounded min and substitutes [0,*], and UMLMultiplicity's
      // constructor is private so nothing can build one behind its back. Kept because the compiler
      // cannot prove that, and reported rather than ignored: if this ever does arrive, the ontology
      // would otherwise be silently weaker than the model, with nothing to say why.
      case UMLMultiplicity(UMLInfiniteCardinality(_), UMLNonNegativeCardinality(maxCardinality)) =>
        diagnostics.error(DiagnosticCode.UnboundedMinMultiplicity,
          s"Reached the writer with multiplicity [*, $maxCardinality] on attribute " +
            s"${umlAttribute.attributeIdentity.getLabel}, which the model should have rejected. No " +
            s"cardinality restriction was asserted.")
      case UMLMultiplicity(UMLNonNegativeCardinality(_), UMLInfiniteCardinality(_)) =>
      case UMLMultiplicity(UMLInfiniteCardinality(_), UMLInfiniteCardinality(_)) =>

    errorMessages


  private def createCompleteDisjointChildren(owlClass: OWLClass, generalizationSet: UMLGeneralizationSet,
                                             errorMessages: mutable.Buffer[String]): Unit =
    logger.trace(s"createCompleteDisjointChildren: owlClass=$owlClass, generalizationSet=$generalizationSet, " +
      s"errorMessages=$errorMessages ${Code.source}")

    val completeDisjointClassesAsIRIs = mutable.Set[IRI]()
    val completeDisjointOWLClasses = mutable.Set[OWLClass]()
    generalizationSet.generalizationSet.foreach { child =>
      val childClass = createOWLClass(child, errorMessages)
      completeDisjointOWLClasses += childClass
      completeDisjointClassesAsIRIs += childClass.getIRI
      createOWLSubClassAxiom(childClass, owlClass, errorMessages)
    }
    // A disjoint union needs two classes. With one child only "complete" says something: every
    // instance of the parent is an instance of that child.
    if completeDisjointOWLClasses.size == 1 then
      createOWLEquivalentClassesAxiom(owlClass, completeDisjointOWLClasses.head, errorMessages)
    else
      createOWLDisjointUnionAxiom(owlClass, completeDisjointOWLClasses, errorMessages)


  private def createCompleteOverlappingChildren(owlClass: OWLClass, generalizationSet: UMLGeneralizationSet,
                                                errorMessages: mutable.Buffer[String]): Unit =
    logger.trace(s"createCompleteOverlappingChildren: owlClass=$owlClass, generalizationSet=$generalizationSet, " +
      s"errorMessages=$errorMessages ${Code.source}")
    val completeOverlappingClassesAsIRIs = mutable.Set[IRI]()
    val completeOverlappingOWLClasses = mutable.Set[OWLClass]()
    generalizationSet.generalizationSet.foreach { child =>
      val childClass: OWLClass = createOWLClass(child, errorMessages)
      completeOverlappingOWLClasses += childClass
      completeOverlappingClassesAsIRIs += childClass.getIRI
      createOWLSubClassAxiom(childClass, owlClass, errorMessages)
    }
    createOWLEquivalentToUnionAxiom(owlClass, completeOverlappingOWLClasses, errorMessages)

  private def createIncompleteDisjointChildren(owlClass: OWLClass, generalizationSet: UMLGeneralizationSet,
                                               errorMessages: mutable.Buffer[String]) =
    logger.trace(s"createIncompleteDisjointChildren: owlClass=$owlClass, generalizationSet=$generalizationSet, " +
      s"errorMessages=$errorMessages ${Code.source}")

    val incompleteDisjointClassesAsIRIs = mutable.Set[IRI]()
    val incompleteDisjointOWLClasses = mutable.Set[OWLClass]()
    generalizationSet.generalizationSet.foreach { child =>
      val childClass = createOWLClass(child, errorMessages)
      incompleteDisjointOWLClasses += childClass
      incompleteDisjointClassesAsIRIs += childClass.getIRI
      createOWLSubClassAxiom(childClass, owlClass, errorMessages)
    }
    createOWLDisjointClassesAxiom(incompleteDisjointOWLClasses, errorMessages)


  private def createIncompleteOverlappingChildren(owlClass: OWLClass, generalizationSet: UMLGeneralizationSet,
                                                  errorMessages: mutable.Buffer[String]): Unit =
    logger.trace(s"createIncompleteOverlappingChildren: owlClass=$owlClass, generalizationSet=$generalizationSet, " +
      s"errorMessages=$errorMessages ${Code.source}")

    val incompleteOverlappingClassesAsIRIs = mutable.Set[IRI]()
    generalizationSet.generalizationSet.foreach { child =>
      val childClass = createOWLClass(child, errorMessages)
      incompleteOverlappingClassesAsIRIs += childClass.getIRI
      createOWLSubClassAxiom(childClass, owlClass, errorMessages)
    }


  private def createDefinitionAnnotation(owlNamedObject: OWLNamedObject,
                                         definition: String,
                                         errorMessages: mutable.Buffer[String]): Unit =
    logger.trace(s"createDefinitionAnnotation: owlNamedObject=$owlNamedObject, definition=$definition, " +
      s"errorMessages=$errorMessages ${Code.source}")
    if definition.nonEmpty then
      val owlClassDefinitionAnnotationAxiom = dataFactory.getOWLAnnotationAssertionAxiom(owlNamedObject.getIRI,
        dataFactory.getOWLAnnotation(dataFactory.getRDFSComment(), dataFactory.getOWLLiteral(definition)))
      if manager.addAxiom(ontology, owlClassDefinitionAnnotationAxiom) == UNSUCCESSFULLY then
        errorMessages += s"Could not add definition=$definition for ${owlNamedObject.getIRI}"

  /**
   * Creates an RDFS label annotation if the label is not empty, otherwise uses the IRI of the OWLNamedObject
   * @param owlNamedObject
   * @param label
   * @param errorMessages
   * @return
   */
  private def createLabelAnnotation(owlNamedObject: OWLNamedObject,
                                    label: String,
                                    errorMessages: mutable.Buffer[String]): OWLAnnotationAssertionAxiom =
    logger.trace(s"createLabelAnnotation: owlNamedObject=$owlNamedObject, label=$label, " +
      s"errorMessages=$errorMessages ${Code.source}")
    if label.nonEmpty then
      createOWLAnnotationAssertionAxiom(owlNamedObject, dataFactory.getRDFSLabel(), label, errorMessages)
    else
      createOWLAnnotationAssertionAxiom(owlNamedObject, dataFactory.getRDFSLabel(), owlNamedObject.getIRI.getIRIString, errorMessages)

  private def createOWLAnnotationAssertionAxiom(owlNamedObject: OWLNamedObject,
                                                owlAnnotationProperty: OWLAnnotationProperty,
                                                literal: String,
                                                errorMessages: mutable.Buffer[String]): OWLAnnotationAssertionAxiom =
    logger.trace(s"createOWLAnnotationAssertionAxiom: owlNamedObject=$owlNamedObject, " +
      s"owlAnnotationProperty=$owlAnnotationProperty, literal=$literal, errorMessages=$errorMessages ${Code.source}")

    if literal.isBlank then
      throw new IllegalArgumentException("Literal cannot be blank")
    val owlAnnotationAssertionAxiom = dataFactory.getOWLAnnotationAssertionAxiom(owlNamedObject.getIRI,
      dataFactory.getOWLAnnotation(owlAnnotationProperty, dataFactory.getOWLLiteral(literal)))
    if manager.addAxiom(ontology, owlAnnotationAssertionAxiom) == UNSUCCESSFULLY then
      errorMessages += s"Could not add annotation assertion for ${owlNamedObject.getIRI} with literal=$literal"
    owlAnnotationAssertionAxiom


  private def createOWLClass(umlClass: UMLClassIdentity, errorMessages: mutable.Buffer[String]): OWLClass =
    val owlClass = dataFactory.getOWLClass(umlClass.getIRI)
    if manager.addAxiom(ontology, dataFactory.getOWLDeclarationAxiom(owlClass)) == UNSUCCESSFULLY then
      errorMessages += s"Could not declare class=${owlClass.getIRI}"
    owlClass

  private def createOWLDisjointClassesAxiom(disjointOWLClasses: mutable.Set[OWLClass],
                                            errorMessages: mutable.Buffer[String]): Unit =
    if disjointOWLClasses.size < 2 then
      logger.warn(s"createOWLDisjointClassesAxiom: disjointOWLClasses.size=${disjointOWLClasses.size} < 2")
    else
      val disjointClassesAxiom = dataFactory.getOWLDisjointClassesAxiom(disjointOWLClasses.asJava)
      if manager.addAxiom(ontology, disjointClassesAxiom) == UNSUCCESSFULLY then
        errorMessages += s"Could not add disjointClasses axiom for ${disjointOWLClasses.map(_.getIRI).mkString(", ")}"

  private def createOWLEquivalentToUnionAxiom(owlClass: OWLClass, completeOverlappingOWLClasses: mutable.Set[OWLClass],
                                          errorMessages: mutable.Buffer[String]): Unit =
    // A union needs two classes. With one child the parent is equivalent to that child, which is
    // what a union of one class would say.
    if completeOverlappingOWLClasses.size == 1 then
      createOWLEquivalentClassesAxiom(owlClass, completeOverlappingOWLClasses.head, errorMessages)
    else if completeOverlappingOWLClasses.isEmpty then
      logger.warn(s"createOWLEquivalentToUnionAxiom: no children for ${owlClass.getIRI}")
    else
      val equivalentToUnionAxiom = dataFactory.getOWLEquivalentClassesAxiom(owlClass,
        dataFactory.getOWLObjectUnionOf(completeOverlappingOWLClasses.asJava))
      if manager.addAxiom(ontology, equivalentToUnionAxiom) == UNSUCCESSFULLY then
        errorMessages += s"Could not add overlappingUnion axiom for ${owlClass.getIRI}" +
          s" equivalent to union of ${completeOverlappingOWLClasses.map(_.getIRI).mkString(", ")}"

  /**
   * A complete generalization set with one child: every instance of the parent is an instance of
   * the child, and the child is a subclass of the parent already, so the two are equivalent.
   * Decision 12 of `docs/specs/shacl-shapes.md`.
   */
  private def createOWLEquivalentClassesAxiom(owlClass: OWLClass, onlyChild: OWLClass,
                                              errorMessages: mutable.Buffer[String]): Unit =
    if manager.addAxiom(ontology, dataFactory.getOWLEquivalentClassesAxiom(owlClass, onlyChild)) == UNSUCCESSFULLY then
      errorMessages += s"Could not add equivalentClasses axiom for ${owlClass.getIRI} and ${onlyChild.getIRI}"

  private def createOWLDisjointUnionAxiom(owlClass: OWLClass, completeDisjointOWLClasses: mutable.Set[OWLClass],
                                       errorMessages: mutable.Buffer[String]): OWLDisjointUnionAxiom =
    val disjointUnionAxiom = dataFactory.getOWLDisjointUnionAxiom(owlClass, completeDisjointOWLClasses.asJava)
    if manager.addAxiom(ontology, disjointUnionAxiom) == UNSUCCESSFULLY then
      errorMessages += s"Could not add disjointUnion axiom for ${owlClass.getIRI}" +
        s" equivalent to disjoint union of ${completeDisjointOWLClasses.map(_.getIRI).mkString(", ")}"
    disjointUnionAxiom


  private def createOWLSubClassAxiom(childClass: OWLClass, superClass: OWLClass,
                                  errorMessages: mutable.Buffer[String]): OWLSubClassOfAxiom =
    val subClassOfAxiom = dataFactory.getOWLSubClassOfAxiom(childClass, superClass)
    if manager.addAxiom(ontology, subClassOfAxiom) == UNSUCCESSFULLY then
      errorMessages += s"Could not add subClassOf axiom for subclass=${childClass.getIRI}, superclass=${superClass.getIRI}"
    subClassOfAxiom


  /**
   * Translates an enumeration to a class that is equivalent to the one-of of its values. Each value
   * is a named individual of that class, and the values are declared pairwise different, since OWL
   * makes no unique name assumption and two literals of an enumeration are never the same thing.
   *
   * An enumeration without values gets the class and nothing more. An empty one-of is not valid
   * OWL 2, and it would assert that the class is empty, which is not what an enumeration that is
   * still being drafted means. A single value has nothing to be different from, so that axiom needs
   * at least two.
   *
   * With --no-enumeration-values every enumeration is translated as one without values is: the
   * class and nothing more. The class stays so that attributes typed by the enumeration keep their
   * range, and so that it keeps its place in the global disjointness axiom.
   */
  private def createAndAnnotateOWLEnumeration(umlEnumeration: UMLEnumeration,
                                              errorMessages: mutable.Buffer[String]): OWLClass =
    logger.trace(s"createAndAnnotateOWLEnumeration: umlEnumeration=$umlEnumeration ${Code.source}")
    val owlClass = dataFactory.getOWLClass(umlEnumeration.getIRI)
    if manager.addAxiom(ontology, dataFactory.getOWLDeclarationAxiom(owlClass)) == UNSUCCESSFULLY then
      errorMessages += s"Could not declare class=${owlClass.getIRI}"
    umlEnumeration.definition.foreach(enumerationDefinition =>
      createDefinitionAnnotation(owlClass, enumerationDefinition.definition, errorMessages))
    createLabelAnnotation(owlClass, umlEnumeration.getLabel, errorMessages)

    val umlValues = if generateEnumerationValues then umlEnumeration.values else Set.empty[UMLEnumerationValue]
    val owlIndividuals = umlValues.map { umlValue =>
      val owlIndividual = dataFactory.getOWLNamedIndividual(umlEnumeration.getValueIRI(umlValue))
      if manager.addAxiom(ontology, dataFactory.getOWLDeclarationAxiom(owlIndividual)) == UNSUCCESSFULLY then
        errorMessages += s"Could not declare individual=${owlIndividual.getIRI}"
      umlValue.definition.foreach(valueDefinition =>
        createDefinitionAnnotation(owlIndividual, valueDefinition.definition, errorMessages))
      createLabelAnnotation(owlIndividual, umlValue.getLabel, errorMessages)
      if manager.addAxiom(ontology, dataFactory.getOWLClassAssertionAxiom(owlClass, owlIndividual)) == UNSUCCESSFULLY then
        errorMessages += s"Could not assert individual=${owlIndividual.getIRI} to be of class=${owlClass.getIRI}"
      owlIndividual
    }

    if owlIndividuals.nonEmpty then
      val equivalentToOneOfAxiom = dataFactory.getOWLEquivalentClassesAxiom(owlClass,
        dataFactory.getOWLObjectOneOf(owlIndividuals.asJava))
      if manager.addAxiom(ontology, equivalentToOneOfAxiom) == UNSUCCESSFULLY then
        errorMessages += s"Could not add equivalentClasses axiom for ${owlClass.getIRI} equivalent to one of " +
          owlIndividuals.map(_.getIRI).mkString(", ")
    if owlIndividuals.size > 1 then
      val differentIndividualsAxiom = dataFactory.getOWLDifferentIndividualsAxiom(owlIndividuals.asJava)
      if manager.addAxiom(ontology, differentIndividualsAxiom) == UNSUCCESSFULLY then
        errorMessages += s"Could not add differentIndividuals axiom for ${owlIndividuals.map(_.getIRI).mkString(", ")}"
    owlClass

  private def processUMLClasses: mutable.Buffer[String] =
    logger.info("processUMLClasses: Start")
    val errorMessages: mutable.Buffer[String] = new ArrayBuffer[String]()
    classes.foreach(umlClass =>
        val owlClass = createAndAnnotateOWLClass(umlClass, errorMessages))
    logger.info("processUMLClasses: Done")
    errorMessages
  end processUMLClasses

  private def processUMLEnumerations: mutable.Buffer[String] =
    logger.info("processUMLEnumerations: Start")
    val errorMessages: mutable.Buffer[String] = new ArrayBuffer[String]()
    enumerations.foreach(umlEnumeration => createAndAnnotateOWLEnumeration(umlEnumeration, errorMessages))
    logger.info("processUMLEnumerations: Done")
    errorMessages

  /**
   * Declares the classifiers the default disjointness assumption covers mutually disjoint, in one
   * axiom that spans classes and enumerations. Which classifiers those are is not decided here:
   * `DefaultDisjointness` decides it for every writer, so that the ontology and the shapes graph
   * state the assumption about the same ones. With --no-owl-global-disjointness there are none.
   */
  private def processGlobalDisjointness: mutable.Buffer[String] =
    val errorMessages: mutable.Buffer[String] = new ArrayBuffer[String]()
    if disjointClassifierIRIs.nonEmpty then
      createOWLDisjointClassesAxiom(disjointClassifierIRIs.map(dataFactory.getOWLClass(_)).to(mutable.Set),
        errorMessages)
    errorMessages

  private def processUMLAttributes: mutable.Buffer[String] =
    logger.info("processUMLAttributes: Start")
    val errorMessages: mutable.Buffer[String] = new ArrayBuffer[String]()
    attributes.foreach(umlAttribute =>
      val owlAttribute = createAndAnnotateOWLAttribute(umlAttribute, errorMessages))
    logger.info("processUMLAttributes: Done")
    errorMessages



  /**
   * Builds the ontology and writes it to the output file, returning everything that went wrong.
   * A failed axiom does not abort the run: the axiom is dropped, a diagnostic is recorded, and
   * the rest of the ontology is still written.
   */
  def generateOWL: Seq[Diagnostic] =
    logger.info("generateOWL: Start")
    val errorMessages = new ListBuffer[String]()
    errorMessages.appendAll(processUMLClasses)
    errorMessages.appendAll(processUMLEnumerations)
    errorMessages.appendAll(processGlobalDisjointness)
    errorMessages.appendAll(processUMLAttributes)
    errorMessages.foreach(diagnostics.error(DiagnosticCode.AxiomAdditionFailed, _))
    try
      manager.saveOntology(ontology, new RDFXMLDocumentFormat(), IRI.create(owlOntologyFile))
    catch
      case e: OWLOntologyStorageException =>
        diagnostics.error(DiagnosticCode.OntologySaveFailed,
          s"Could not save the ontology to $owlOntologyFile: ${e.getMessage}")
    logger.info("generateOWL: Done")
    diagnostics.toSeq
  end generateOWL
  
end UML2OWLWriter
