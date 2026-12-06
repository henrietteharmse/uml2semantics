package org.uml2semantics.reader

import com.typesafe.scalalogging.Logger
import org.uml2semantics.diagnostics.{DiagnosticCode, Diagnostics, SourceLocation, UMLModelException}
import org.uml2semantics.model.{CoveringConstraint, PrefixNamespace, UMLClass}
import org.uml2semantics.model.cache.{ClassCache, EnumerationCache}

import scala.collection.mutable

object ReaderHelper:
  private val logger = Logger("ReaderHelper")

  /**
   * Attaches to each parent the classes that named it. A parent that cannot be a class is reported
   * and skipped, leaving its children as they are: the one way that happens is a parent that names
   * an enumeration, which a source read earlier may have supplied.
   */
  def populateParentsWithTheirChildren(parentToChildrenMap: mutable.Map[String, mutable.Set[String]],
                                       ontologyPrefix: PrefixNamespace,
                                       diagnostics: Diagnostics,
                                       location: SourceLocation): Unit =

    parentToChildrenMap.foreach { (parent, children) =>
      try
        // The parent is built again with nothing but its identity and these children. Building
        // caches it, and the cache merges it into the parent as read so far.
        UMLClass.builder(ontologyPrefix)
          .withNameOrCurie(parent)
          .withChildren(parent, children.toSet)
          .build
      catch
        case e: UMLModelException =>
          val message = s"Parent '$parent' of ${children.toSeq.sorted.mkString("'", "', '", "'")} was not read: " +
            e.getMessage
          logger.error(message)
          diagnostics.error(e.code, message, Some(location))
    }

  /**
   * A complete generalization set with one child says that every instance of the parent is an
   * instance of that child, and both writers translate it so. It is reported because the tool
   * cannot tell a set that is meant from one that is still being drafted, and because it makes the
   * parent and the child the same class. This runs once every input has been read, and once for
   * both files, because the children of a set may come from more than one source.
   */
  def reportCompleteGeneralizationSetsWithOneChild(diagnostics: Diagnostics): Unit =
    val parentsWithOnlyChild =
      for
        umlClass <- ClassCache.getClasses.toSeq
        generalizationSet <- umlClass.children.setOfGeneralizationSets.toSeq
        if generalizationSet.coveringConstraint == CoveringConstraint.Complete
        children = generalizationSet.generalizationSet.toSeq.distinctBy(_.getIRI)
        if children.size == 1
      yield umlClass.getLabel -> children.head.getLabel

    parentsWithOnlyChild.sorted.foreach { (parent, child) =>
      val message = s"The generalization set of '$parent' is complete and has one child, '$child', so every " +
        s"instance of '$parent' is taken to be an instance of '$child': the ontology declares the two classes " +
        s"equivalent, and the shapes graph asks every '$parent' to be a '$child'. If the set is still being " +
        s"drafted, give it its other children or mark it incomplete."
      logger.warn(message)
      diagnostics.warn(DiagnosticCode.CompleteGeneralizationSetWithOneChild, message)
    }

  /**
   * An enumeration without values is accepted, for the same reason a blank attribute type is: the
   * tool cannot tell an omission from a model that is still being drafted, so it keeps the
   * enumeration and says something. This runs once every input has been read, because only then is
   * it known which enumerations ended up with no values: one source may declare an enumeration
   * and another give it its values.
   */
  def reportEnumerationsWithoutValues(diagnostics: Diagnostics): Unit =
    EnumerationCache.getEnumerations.filter(_.values.isEmpty).toSeq.sortBy(_.getLabel).foreach { umlEnumeration =>
      val message = s"Enumeration '${umlEnumeration.getLabel}' has no values."
      logger.warn(message)
      diagnostics.warn(DiagnosticCode.EnumerationWithoutValues, message, EnumerationCache.whereDeclared(umlEnumeration))
    }
