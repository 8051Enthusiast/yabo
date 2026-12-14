use std::sync::Arc;

use yaboc_ast::expr::{BtMarkKind, WiggleKind};
use yaboc_base::error::SilencedError;
use yaboc_base::{error::SResult, interner::DefId};
use yaboc_expr::{ExprHead, Expression, FetchExpr, FetchKindData, ShapedData, TakeRef};
use yaboc_hir::{ExprId, HirNode};
use yaboc_resolve::expr::{EvalKind, Origin, Resolved, ResolvedAtom, ValVarOp};
use yaboc_resolve::expr::{ValBinOp, ValUnOp};

use crate::Dependents;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Default)]
pub struct BacktrackStatus(u8);

impl BacktrackStatus {
    pub fn eval(self, bt_kind: Option<BtMarkKind>) -> Self {
        match bt_kind {
            Some(BtMarkKind::KeepBt) => Self(1),
            None => Self(self.0 >> 1 | (self.0 & 1)),
            Some(BtMarkKind::RemoveBt) => Self(self.0 & 1),
        }
    }

    pub fn has_backtracked(self) -> bool {
        self.0 & 1 != 0
    }

    fn backtrack_if(self, s: bool) -> Self {
        Self((s as u8) | self.0)
    }

    pub fn can_backtrack(self) -> bool {
        self.0 & 2 != 0
    }

    fn can_backtrack_if(self, s: bool) -> Self {
        Self(self.0 | (s as u8) << 1)
    }

    fn combine_then(self, then: Self) -> Self {
        Self(then.0 | (self.0 & 1))
    }

    fn combine_else(self, else_: Self) -> Self {
        Self(else_.0 | (self.0 & !1))
    }

    fn combine_compose(self, others: &[&Self]) -> Self {
        // for a desugared compose application, we do not require the backtrack
        // annotation (?) on the operator itself, but allow the arguments to have
        // it.
        // however, their can_backtrack status only becomes effective if both
        // the function and the parser is applied, hence the shift left by 2
        let arg_can_backtrack = others.iter().any(|s| s.can_backtrack());
        let has_backtracked = others.iter().any(|s| s.has_backtracked());
        self.backtrack_if(has_backtracked) | Self((arg_can_backtrack as u8) << 2)
    }

    fn empty() -> Self {
        Self(0)
    }
}

impl std::ops::BitOr for BacktrackStatus {
    type Output = Self;

    fn bitor(self, rhs: Self) -> Self::Output {
        Self(self.0 | rhs.0)
    }
}

pub type ExprBacktrackData = ShapedData<Vec<BacktrackStatus>, Resolved>;

pub fn expr_backtrack_status(db: &dyn Dependents, expr: ExprId) -> SResult<Arc<ExprBacktrackData>> {
    Resolved::fetch_expr(db, expr)?
        .take_ref()
        .try_scan(|head| -> Result<BacktrackStatus, _> {
            Ok(match head {
                ExprHead::Niladic(
                    ResolvedAtom::Val(_) | ResolvedAtom::Captured(_) | ResolvedAtom::ParserDef(_),
                ) => BacktrackStatus::empty(),
                ExprHead::Niladic(ResolvedAtom::Block(b, _)) => BacktrackStatus::empty()
                    .can_backtrack_if(db.can_backtrack(b.0).unwrap_or(false)),
                ExprHead::Niladic(_) => BacktrackStatus::empty(),
                ExprHead::Monadic(ValUnOp::Dot(_, acc), status) => {
                    status.backtrack_if(acc.map(|x| x.can_backtrack()).unwrap_or(false))
                }
                ExprHead::Monadic(
                    ValUnOp::Wiggle(_, kind @ (WiggleKind::Expect | WiggleKind::If)),
                    status,
                ) => status.backtrack_if(kind == WiggleKind::If),
                ExprHead::Monadic(ValUnOp::EvalFun(EvalKind::IfInnerBlock), status) => {
                    status.eval(Some(BtMarkKind::KeepBt))
                }
                ExprHead::Monadic(ValUnOp::EvalFun(eval_kind), status) => {
                    status.backtrack_if(eval_kind == EvalKind::Backtrack(BtMarkKind::KeepBt))
                }
                ExprHead::Monadic(_, status) => *status,
                ExprHead::Dyadic(ValBinOp::ParserApply(mark), [lhs, rhs]) => {
                    (*rhs | *lhs).backtrack_if(mark == Some(BtMarkKind::KeepBt))
                }
                ExprHead::Dyadic(ValBinOp::Else, [lhs, rhs]) => lhs.combine_else(*rhs),
                ExprHead::Dyadic(ValBinOp::Then, [lhs, rhs]) => lhs.combine_then(*rhs),
                ExprHead::Dyadic(
                    ValBinOp::Equals
                    | ValBinOp::Greater
                    | ValBinOp::GreaterEq
                    | ValBinOp::Lesser
                    | ValBinOp::LesserEq
                    | ValBinOp::Uneq,
                    [lhs, rhs],
                ) => (*lhs | *rhs).backtrack_if(true),
                ExprHead::Dyadic(_, [lhs, rhs]) => *lhs | *rhs,
                ExprHead::Variadic(ValVarOp::PartialApply(Origin::Compose), inner) => {
                    inner[0].combine_compose(&inner[1..])
                }
                ExprHead::Variadic(_, inner) => {
                    inner[0].backtrack_if(inner[1..].iter().any(|status| status.has_backtracked()))
                }
            })
        })
        .map(Arc::new)
}

impl<DB: Dependents + ?Sized> FetchKindData<BacktrackStatus, ExprId, DB> for Resolved {
    type Err = SilencedError;
    type Data = Arc<ExprBacktrackData>;

    fn fetch_kind_data(db: &DB, id: ExprId) -> Result<Self::Data, Self::Err> {
        db.expr_backtrack_status(id)
    }
}

pub fn can_backtrack(db: &dyn Dependents, def: DefId) -> SResult<bool> {
    let result = match db.hir_node(def)? {
        HirNode::Expr(e) => db
            .expr_backtrack_status(e.id)?
            .root_data()
            .has_backtracked(),
        HirNode::Let(l) => db
            .expr_backtrack_status(l.expr)?
            .root_data()
            .has_backtracked(),
        HirNode::Parse(p) => db
            .expr_backtrack_status(p.expr)?
            .root_data()
            .eval(p.bt)
            .has_backtracked(),
        HirNode::Choice(c) => db.can_backtrack(c.subcontexts.last().unwrap().0)?,
        HirNode::ChoiceIndirection(_) => false,
        HirNode::Context(c) => c
            .children
            .iter()
            .any(|c| db.can_backtrack(*c).unwrap_or(false)),
        HirNode::Block(b) => db.can_backtrack(b.root_context.0)?,
        _ => false,
    };
    Ok(result)
}
