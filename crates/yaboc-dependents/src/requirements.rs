use hir::ExprId;
use yaboc_ast::expr::{BtMarkKind, WiggleKind};
use yaboc_expr::FetchKindData;
use yaboc_resolve::expr::{EvalKind, ValBinOp, ValUnOp};

use super::*;

pub fn expr_reqs(
    db: &dyn Dependents,
    expr_id: ExprId,
) -> SResult<Arc<ShapedData<Vec<ExprDepData>, Resolved>>> {
    let expr = Resolved::expr_with_data::<BacktrackStatus>(db, expr_id)?;
    let expr_ref = expr.take_ref();
    let mut ret: ShapedData<Vec<ExprDepData>, Resolved> = expr
        .take_ref()
        .data
        .map(|x| ExprDepData {
            reqs: RequirementMatrix::id(),
            bt: *x,
        })
        .collect();
    let val_to_val = RequirementMatrix::outer(NeededBy::Val.into(), NeededBy::Val.into());
    let bt_to_bt = RequirementMatrix::outer(NeededBy::Backtrack.into(), NeededBy::Backtrack.into());
    let bt_to_val = RequirementMatrix::outer(NeededBy::Val.into(), NeededBy::Backtrack.into());
    let val_to_bt = RequirementMatrix::outer(NeededBy::Backtrack.into(), NeededBy::Val.into());
    for (idx, (part, bt)) in expr_ref.iter_parts_with_idx().rev() {
        let current = ret[idx].reqs;
        let mut mat = val_to_val;
        if bt.has_backtracked() {
            mat |= bt_to_bt;
        }
        ret[idx].reqs = mat * current;
        match part {
            ExprHead::Niladic(_) => {}
            ExprHead::Monadic(op, inner) => {
                use ValUnOp::*;
                let mut inner_mat = RequirementMatrix::id();
                match op {
                    EvalFun(EvalKind::IfInnerBlock) if expr.data[inner].can_backtrack() => {
                        // if the inner function can backtrack,
                        // we need to know its value to know whether to backtrack
                        inner_mat |= bt_to_val
                    }
                    EvalFun(EvalKind::Backtrack(BtMarkKind::KeepBt)) => inner_mat |= bt_to_val,
                    Wiggle(_, WiggleKind::If | WiggleKind::Is)
                    | Dot(_, Some(BtMarkKind::KeepBt)) => {
                        // this checks the inner value, which means we need to know
                        // the value to know whether to backtrack
                        inner_mat |= bt_to_val
                    }
                    Wiggle(..) | Dot(..) | Size | GetAddr | Not | Neg | Reverse | Popcount
                    | EvalFun(_) => (),
                }
                ret[inner].reqs = inner_mat * current;
            }
            ExprHead::Dyadic(op, [lhs, rhs]) => {
                use ValBinOp::*;
                let mut lhs_mat @ mut rhs_mat = RequirementMatrix::id();
                match op {
                    ParserApply(Some(BtMarkKind::KeepBt)) => {
                        // if the rhs is backtrackable, we need to know both values
                        // to evaluate
                        lhs_mat |= bt_to_val;
                        rhs_mat |= bt_to_val;
                    }
                    Else => {
                        // to know the value, we need to know whether the lhs backtracks
                        lhs_mat |= val_to_bt;
                    }
                    Then => {
                        // the value of the lhs is ignored, so we only need backtracking
                        lhs_mat = bt_to_bt;
                    }
                    LesserEq | Lesser | GreaterEq | Greater | Uneq | Equals => {
                        lhs_mat |= bt_to_val;
                        rhs_mat |= bt_to_val;
                    }
                    And
                    | Xor
                    | Or
                    | ShiftR
                    | ShiftL
                    | Minus
                    | Plus
                    | Div
                    | Modulo
                    | Mul
                    | ClMul
                    | ParserApply(None | Some(BtMarkKind::RemoveBt))
                    | Range => {}
                }
                ret[lhs].reqs = lhs_mat * current;
                ret[rhs].reqs = rhs_mat * current;
            }
            ExprHead::Variadic(_, args) => {
                for &arg in args.iter() {
                    ret[arg].reqs = current;
                }
            }
        }
    }
    Ok(Arc::new(ret))
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Default)]
pub struct ExprDepData {
    pub reqs: RequirementMatrix,
    pub bt: BacktrackStatus,
}

impl<DB: Dependents + ?Sized> FetchKindData<ExprDepData, ExprId, DB> for Resolved {
    type Err = SilencedError;

    type Data = Arc<ShapedData<Vec<ExprDepData>, Resolved>>;

    fn fetch_kind_data(db: &DB, id: ExprId) -> Result<Self::Data, Self::Err> {
        db.expr_reqs(id)
    }
}
