A private trait written inside a qualified path such as `<m::S as m::Private>::Item` or `<m::S as m::Private>::make()` now reports a visibility error (`2-0003`) instead of panicking.
