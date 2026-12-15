package scalausers.view

/** The ids of elements that the app finds in the document. */
object Ids {

  /** The root element of the app in `index.html`. */
  val App: String = "app"

  val Main: String = "main"

  /** The heading of the page, which gets the focus after a move to another page. */
  val PageTitle: String = "page-title"

  val Search: String = "search"

  /** The button "Add a company" in the header and its menu, together. A click or a focus move outside it closes the
    * menu.
    */
  val AddCompany: String = "add-company"

  /** The button "Add a company", which gets the focus back when Escape closes its menu. */
  val AddCompanyButton: String = "add-company-button"

  /** The menu of the button "Add a company", with a link to each issue form. */
  val AddCompanyMenu: String = "add-company-menu"
}
