package org.uml2semantics.writer

import org.uml2semantics.diagnostics.{Diagnostic, DiagnosticCode, Diagnostics}
import org.uml2semantics.model.{UMLClass, UMLEnumeration}

import scala.collection.mutable

/**
 * The default disjointness assumption of a model: UML classifiers are taken to denote disjoint sets
 * unless the diagram says otherwise.
 *
 * It is worked out here, once per run, because each writer states it in its own file: the OWL
 * writer as one disjointness axiom, the SHACL writer as the shape of rule 32 of
 * `docs/specs/shacl-shapes.md`. Both must state it about the same classifiers, and a classifier
 * that was left out must be reported once, not once by each writer.
 *
 * @param classifierIRIs the classifiers the assumption covers, by IRI
 * @param relaxations    one warning for each group of classifiers that was left out, because
 *                       declaring them disjoint would contradict the model
 */
case class DefaultDisjointness(classifierIRIs: Set[String], relaxations: Seq[Diagnostic])

object DefaultDisjointness:

  private val switches = "Use --no-owl-global-disjointness to leave the assumption out of the ontology, " +
    "and --no-shacl-global-disjointness to leave it out of the shapes graph."

  /**
   * The classifiers the assumption covers are the classes with no parents, less any that share a
   * descendant with another of them, and the enumerations, less any that share a value with
   * another enumeration.
   *
   * A class with a parent is left out because disjointness within a hierarchy is the business of
   * the generalization set, and because a class is never disjoint from its own superclass. A class
   * having *children* does not exclude it: that says nothing about how it relates to classes
   * outside its hierarchy. An enumeration has no parents, a value is never an instance of a UML
   * class, and a value belongs to one enumeration.
   */
  def of(classes: Set[UMLClass], enumerations: Set[UMLEnumeration]): DefaultDisjointness =
    val diagnostics = new Diagnostics

    val parentIRIsByChildIRI = mutable.Map[String, mutable.Set[String]]()
    val labelsByIRI = mutable.Map[String, String]()
    classes.foreach { umlClass =>
      val parentIRI = umlClass.getIRI
      labelsByIRI += (parentIRI -> umlClass.getLabel)
      umlClass.children.setOfGeneralizationSets.foreach(_.generalizationSet.foreach { child =>
        parentIRIsByChildIRI.getOrElseUpdate(child.getIRI, mutable.Set[String]()) += parentIRI
      })
    }

    val rootIRIs = classes.map(_.getIRI) -- parentIRIsByChildIRI.keySet
    val relaxedRootIRIs = rootsWithSharedDescendants(rootIRIs, parentIRIsByChildIRI, labelsByIRI, diagnostics)
    val relaxedEnumerationIRIs = enumerationsWithSharedValues(enumerations, diagnostics)

    DefaultDisjointness(
      (rootIRIs -- relaxedRootIRIs) ++ (enumerations.map(_.getIRI) -- relaxedEnumerationIRIs),
      diagnostics.toSeq)

  /**
   * Two classes declared disjoint cannot have a common subclass, or that subclass can have no
   * instance, and two roots can perfectly well share one. Those roots are what this returns.
   *
   * Descendants, not children: a root can contradict another through a grandchild, so the test is
   * whether a class has more than one root among its *ancestors*. Where it does, all of them are
   * returned and not only the one that would suffice, because which one to keep would be
   * arbitrary. Single inheritance is untouched however deep it runs: a chain has exactly one root,
   * and one class cannot contradict itself.
   */
  private def rootsWithSharedDescendants(rootIRIs: Set[String],
                                         parentIRIsByChildIRI: collection.Map[String, mutable.Set[String]],
                                         labelsByIRI: collection.Map[String, String],
                                         diagnostics: Diagnostics): Set[String] =
    def ancestorsOf(classIRI: String): Set[String] =
      val ancestors = mutable.Set[String]()
      val pending = mutable.Stack[String]()
      pending.pushAll(parentIRIsByChildIRI.getOrElse(classIRI, mutable.Set[String]()))
      while pending.nonEmpty do
        val ancestor = pending.pop()
        // A generalization cycle would otherwise loop forever; `add` reports whether this is new.
        if ancestor != classIRI && ancestors.add(ancestor) then
          pending.pushAll(parentIRIsByChildIRI.getOrElse(ancestor, mutable.Set[String]()))
      ancestors.toSet

    // In the order of the IRIs, so that the warnings of one run are the warnings of the next.
    parentIRIsByChildIRI.keys.toSeq.sorted.flatMap { descendantIRI =>
      val contradictoryRootIRIs = ancestorsOf(descendantIRI).intersect(rootIRIs)
      if contradictoryRootIRIs.size > 1 then
        val childLabel = labelsByIRI.getOrElse(descendantIRI, descendantIRI)
        val ancestorLabels = contradictoryRootIRIs.toSeq
          .map(rootIRI => labelsByIRI.getOrElse(rootIRI, rootIRI)).sorted
        diagnostics.warn(DiagnosticCode.GlobalDisjointnessRelaxed,
          s"$childLabel inherits from ${ancestorLabels.mkString(" and ")}, which the default disjointness " +
            s"assumption would have declared mutually disjoint, leaving $childLabel without instances. They " +
            s"were left out of the assumption. $switches")
        contradictoryRootIRIs
      else Set.empty
    }.toSet

  /**
   * Two enumerations declared disjoint cannot share a value: the shared value would belong to two
   * classifiers that have nothing in common. Name-only values never collide, because each is
   * qualified by its enumeration, but two enumerations can be given the same curie for a value.
   * Those enumerations are what this returns, all of them and not all but one, because which to
   * keep would be arbitrary.
   */
  private def enumerationsWithSharedValues(enumerations: Set[UMLEnumeration],
                                           diagnostics: Diagnostics): Set[String] =
    val enumerationsByValueIRI = mutable.Map[String, mutable.Set[UMLEnumeration]]()
    enumerations.foreach(umlEnumeration => umlEnumeration.values.foreach(umlValue =>
      enumerationsByValueIRI.getOrElseUpdate(umlEnumeration.getValueIRI(umlValue), mutable.Set()) += umlEnumeration))

    val sharedValueLabelsByEnumerations = mutable.Map[Set[UMLEnumeration], mutable.Set[String]]()
    enumerationsByValueIRI.foreach { (valueIRI, sharingEnumerations) =>
      if sharingEnumerations.size > 1 then
        val valueLabel = sharingEnumerations.head.values.find(sharingEnumerations.head.getValueIRI(_) == valueIRI)
          .map(_.getLabel).getOrElse(valueIRI)
        sharedValueLabelsByEnumerations.getOrElseUpdate(sharingEnumerations.toSet, mutable.Set()) += valueLabel
    }

    sharedValueLabelsByEnumerations.toSeq.sortBy((sharing, _) => sharing.toSeq.map(_.getLabel).sorted.mkString(" "))
      .flatMap { (sharingEnumerations, valueLabels) =>
        diagnostics.warn(DiagnosticCode.GlobalDisjointnessRelaxed,
          s"Enumerations ${sharingEnumerations.toSeq.map(_.getLabel).sorted.mkString(" and ")} share the " +
            s"value ${valueLabels.toSeq.sorted.mkString(", ")}, which the default disjointness assumption " +
            s"would have declared a value of two disjoint classifiers. They were left out of the " +
            s"assumption. $switches")
        sharingEnumerations.map(_.getIRI)
      }.toSet
