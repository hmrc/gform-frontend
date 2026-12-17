/*
 * Copyright 2023 HM Revenue & Customs
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package uk.gov.hmrc.gform.sharedmodel.formtemplate

import cats.data.NonEmptyList
import julienrf.json.derived
import play.api.libs.json.OFormat
import uk.gov.hmrc.gform.models.{ AllSections, IndexedSection }
import uk.gov.hmrc.gform.sharedmodel.formtemplate.JsonUtils._
import uk.gov.hmrc.gform.sharedmodel.SmartString
import com.softwaremill.quicklens._

sealed trait FormKind extends Product with Serializable {
  def fold[B](f: FormKind.Classic => B)(g: FormKind.TaskList => B): B =
    this match {
      case n: FormKind.Classic  => f(n)
      case r: FormKind.TaskList => g(r)
    }

  def foldNested[B](f: NonEmptyList[TaskSection] => B)(g: List[Section] => B): B =
    fold(classic => g(classic.sections))(taskList => f(taskList.sections))

  def allCustomExprs: List[Expr] =
    fold(_ => List.empty[Expr]) { taskList =>
      taskList.sections.toList.flatMap { taskSection =>
        taskSection.title.allInterpolations.map(_.expr) ++ taskSection.tasks.toList.flatMap { task =>
          task.title.allInterpolations.map(_.expr) ++
            task.includeIf.toList.flatMap(_.booleanExpr.expr.allExpressions) ++
            task.startIf.toList.flatMap(_.booleanExpr.expr.allExpressions) ++
            task.notRequiredIf.toList.flatMap(_.booleanExpr.expr.allExpressions)
        }
      }
    }

  val allEnterableFields: List[FormComponent] = fold[List[FormComponent]] { classic =>
    classic.sections.toList.flatMap { s =>
      s.allPages.flatMap(_.allEnterableFormComponents)
    }
  } { taskList =>
    taskList.sections.toList.flatMap { taskSection =>
      taskSection.tasks.toList.flatMap { task =>
        task.allEnterableFormComponents()
      }
    }
  }

  val allGroups: List[FormComponent] = fold[List[FormComponent]] { classic =>
    classic.sections.toList.flatMap { s =>
      s.allPages.flatMap(_.allGroups)
    }
  } { taskList =>
    taskList.sections.toList.flatMap { taskSection =>
      taskSection.tasks.toList.flatMap { task =>
        Nil
      }
    }
  }

  val allAddAnotherQuestions: List[FormComponent] = fold[List[FormComponent]] { classic =>
    classic.sections.toList.flatMap { s =>
      s.maybeAddAnotherQuestion.toList
    }
  } { taskList =>
    taskList.sections.toList.flatMap { taskSection =>
      taskSection.tasks.toList.flatMap { task =>
        task.allAddAnotherQuestions()
      }
    }
  }

  val allSections: AllSections = fold[AllSections] { classic =>
    AllSections.Classic(classic.sections.zipWithIndex.map { case (s, i) =>
      IndexedSection.SectionIndex(s, TemplateSectionIndex(i))
    })
  } { taskList =>
    AllSections.TaskList {
      taskList.sections.zipWithIndex.flatMap { case (taskSection, taskSectionIndex) =>
        taskSection.tasks.zipWithIndex.map { case (task, taskIndex) =>
          Coordinates(TaskSectionNumber(taskSectionIndex), TaskNumber(taskIndex)) -> updateIncludeIf(
            task.sections.toList,
            task.includeIf,
            task.notRequiredIf
          ).zipWithIndex.map { case (s, i) => IndexedSection.SectionIndex(s, TemplateSectionIndex(i)) }
        }
      }
    }
  }

  private def updateIncludeIf(
    sections: List[Section],
    includeIf: Option[IncludeIf],
    notRequiredIf: Option[IncludeIf]
  ): List[Section] =
    sections.map {
      case s: Section.NonRepeatingPage =>
        s.modify(_.page.includeIf)
          .using(andIncludeIfs(_, includeIf))
          .modify(_.page.notRequiredIf)
          .using(andIncludeIfs(_, notRequiredIf))
      case s: Section.RepeatingPage =>
        s.modify(_.page.includeIf)
          .using(andIncludeIfs(_, includeIf))
          .modify(_.page.notRequiredIf)
          .using(andIncludeIfs(_, notRequiredIf))
      case s: Section.AddToList =>
        s.modify(_.includeIf)
          .using(andIncludeIfs(_, includeIf))
          .modify(_.notRequiredIf)
          .using(andIncludeIfs(_, notRequiredIf))
    }

  private def andIncludeIfs(includeIf1: Option[IncludeIf], includeIf2: Option[IncludeIf]): Option[IncludeIf] =
    (includeIf1, includeIf2) match {
      case (Some(IncludeIf(expr1)), Some(IncludeIf(expr2))) => Some(IncludeIf(expr1.map(And(_, expr2.expr))))
      case (Some(IncludeIf(expr1)), None)                   => Some(IncludeIf(expr1))
      case (None, Some(IncludeIf(expr2)))                   => Some(IncludeIf(expr2))
      case (None, None)                                     => None
    }

}

object FormKind {

  final case class Classic(sections: List[Section]) extends FormKind

  object Classic {
    implicit val format: OFormat[Classic] = derived.oformat()
  }

  final case class TaskList(sections: NonEmptyList[TaskSection]) extends FormKind

  object TaskList {
    implicit val format: OFormat[TaskList] = derived.oformat()
  }

  implicit val format: OFormat[FormKind] = derived.oformat()

}

final case class TaskSection(
  title: SmartString,
  tasks: NonEmptyList[Task]
) {
  val sections: NonEmptyList[Section] = tasks.flatMap(_.sections)
}
object TaskSection {
  implicit val format: OFormat[TaskSection] = derived.oformat()
}

final case class Task(
  id: Option[TaskId],
  title: SmartString,
  sections: NonEmptyList[Section],
  summarySection: Option[SummarySection],
  declarationSection: Option[DeclarationSection],
  includeIf: Option[IncludeIf],
  caption: Option[SmartString],
  startIf: Option[IncludeIf],
  notRequiredIf: Option[IncludeIf],
  hint: Option[SmartString]
) {
  def allEnterableFormComponents(): List[FormComponent] =
    sections.toList.flatMap(_.allPages).flatMap(_.allEnterableFormComponents)

  def allAddAnotherQuestions(): List[FormComponent] =
    sections.toList.flatMap(_.maybeAddAnotherQuestion)
}

object Task {
  implicit val format: OFormat[Task] = derived.oformat()
}
