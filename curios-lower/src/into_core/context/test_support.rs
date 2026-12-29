//! What a census asks of a context and a module's table that no lowering does: a body's scope bound one label at a time, as its declarations and its `use` declarations left it, and a table holding the labels a record names and no others.

use super::*;

impl Context<'_> {
    /// Bind `label` to `target` in this body's scope, as a `use` brings one in where `imported`: a label a `use` brought in marks the site it came through as used, and no guard answers for it at a path's head (`Context::guarded`).
    pub fn bound_as<T: Target>(
        &mut self,
        label: &str,
        target: T,
        imported: bool,
    ) -> Result<(), Error> {
        if imported {
            self.open_site(UseSite {
                body: self.prefix,
                line: None,
                span: None,
                what: UseSiteKind::Glob(String::new()),
                exported: false,
                used: false,
            });
            let site = self.current_site.expect("a site just opened");
            self.close_site();
            T::scope_mut(self).sites.insert(label.to_string(), site);
        }

        self.bind(label.to_string(), None, target)
    }
}

impl ModuleInfo {
    /// Declare the child `label` as `info` says, beside what this module holds already.
    pub(crate) fn holding_child(&mut self, label: &str, info: ChildInfo) {
        self.children.insert(label.to_string(), info);
    }

    /// Declare the binding `label`, `pub` where `vis_pub`, beside what this module holds already.
    pub(crate) fn holding_binding(&mut self, label: &str, vis_pub: bool) {
        self.bindings.insert(label.to_string(), vis_pub);
    }
}
