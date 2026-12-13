use std::marker::PhantomData;

// Uses autoref specialization to test whether a concrete type implements `Clone` without
// depending on compiler diagnostic wording (unlike `trybuild` stderr snapshots).
struct CloneProbe<T>(PhantomData<T>);

impl<T> CloneProbe<T> {
    const fn new() -> Self {
        Self(PhantomData)
    }
}

trait IsClone {
    fn is_clone(&self) -> bool {
        true
    }
}

impl<T: Clone> IsClone for &CloneProbe<T> {}

trait IsNotClone {
    fn is_clone(&self) -> bool {
        false
    }
}

impl<T> IsNotClone for CloneProbe<T> {}

macro_rules! implements_clone {
    ($ty:ty) => {
        (&&CloneProbe::<$ty>::new()).is_clone()
    };
}

mod non_clone_storage {
    use rusty_lr::lr1;

    pub struct NotClone;

    lr1! {
        %tokentype char;
        %start S;

        S(NotClone): { NotClone };
    }
}

mod clone_storage {
    use rusty_lr::lr1;

    #[derive(Clone)]
    pub struct CloneValue;

    lr1! {
        %tokentype char;
        %start S;

        S(CloneValue): { CloneValue };
    }
}

mod glr_clone_storage {
    use rusty_lr::lr1;

    #[derive(Clone)]
    pub struct CloneValue;

    lr1! {
        %glr;
        %tokentype char;
        %start S;

        S(CloneValue): { CloneValue };
    }
}

#[test]
fn non_clone_storage_compiles_and_context_is_not_clone() {
    assert!(!implements_clone!(non_clone_storage::NotClone));
    assert!(!implements_clone!(non_clone_storage::Data));
    assert!(!implements_clone!(non_clone_storage::SContext));

    let mut context = non_clone_storage::SContext::with_default_userdata();
    let (_value, _userdata) = context.accept().unwrap();
}

#[test]
fn clone_storage_context_implements_clone() {
    assert!(implements_clone!(clone_storage::CloneValue));
    assert!(implements_clone!(clone_storage::Data));
    assert!(implements_clone!(clone_storage::SContext));

    let mut context = clone_storage::SContext::with_default_userdata();
    let mut cloned = context.clone();
    let (_value, _userdata) = context.accept().unwrap();
    let (_cloned_value, _cloned_userdata) = cloned.accept().unwrap();

    assert!(implements_clone!(glr_clone_storage::SContext));
    assert!(implements_clone!(glr_clone_storage::SBfsContext));
    assert!(implements_clone!(glr_clone_storage::SDfsContext));
    assert_eq!(
        std::any::TypeId::of::<glr_clone_storage::SContext>(),
        std::any::TypeId::of::<glr_clone_storage::SDfsContext>()
    );

    let mut dfs: glr_clone_storage::SDfsContext =
        glr_clone_storage::SContext::with_default_userdata();
    let mut dfs_cloned = dfs.clone();
    let _ = dfs.accept().unwrap();
    let _ = dfs_cloned.accept().unwrap();

    let mut bfs = glr_clone_storage::SBfsContext::with_default_userdata();
    let mut bfs_cloned = bfs.clone();
    let _ = bfs.accept().unwrap();
    let _ = bfs_cloned.accept().unwrap();
}
