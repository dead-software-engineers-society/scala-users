package scalausers.app

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import scalausers.WebGens

/** The `Eq` instances that Kittens derives for the model give the same answer as `==`. */
object ModelEqSpec extends Properties {

  override def tests: List[Test] = List(
    property("Eq[Model] is reflexive", modelReflexive),
    property("Eq[Model] agrees with == for 2 models", modelAgrees),
    property("Eq[Model] sees a change of one field", modelField),
    property("Eq[Model] sees a change of the menu of \"Add a company\"", modelAddMenu),
    property("Eq[LoadError] agrees with == for 2 errors", loadErrorAgrees),
  )

  def modelReflexive: Property =
    for {
      model <- WebGens.genModel.log("model")
    } yield Result.assert(model === model)

  def modelAgrees: Property =
    for {
      a <- WebGens.genModel.log("a")
      b <- WebGens.genModel.log("b")
    } yield (a === b) ==== (a == b)

  def modelField: Property =
    for {
      model <- WebGens.genModel.log("model")
      text  <- Gen.string(Gen.alpha, Range.linear(1, 10)).log("text")
      changed = model.copy(query = model.query.copy(text = model.query.text + text))
    } yield Result.assert(model =!= changed)

  def modelAddMenu: Property =
    for {
      model <- WebGens.genModel.log("model")
      changed = model.copy(addMenu = model.addMenu match {
                  case AddMenu.Closed => AddMenu.Open
                  case AddMenu.Open => AddMenu.Closed
                })
    } yield Result.assert(model =!= changed)

  def loadErrorAgrees: Property = {
    val genError: Gen[LoadError] =
      Gen.choice1(
        Gen.int(Range.linear(400, 402)).map(LoadError.HttpStatus.apply),
        Gen.element1("a", "b").map(LoadError.InvalidData.apply),
        Gen.element1("a", "b").map(LoadError.RequestFailed.apply),
      )
    for {
      a <- genError.log("a")
      b <- genError.log("b")
    } yield (a === b) ==== (a == b)
  }
}
