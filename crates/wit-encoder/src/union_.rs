use crate::UnionCase;

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Default)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[cfg_attr(feature = "serde", serde(rename_all = "kebab-case"))]
pub struct Union {
    pub(crate) cases: Vec<UnionCase>,
}

impl Union {
    pub fn empty() -> Self {
        Self::default()
    }

    pub fn case(&mut self, case: impl Into<UnionCase>) {
        self.cases.push(case.into());
    }

    pub fn cases(&self) -> &[UnionCase] {
        &self.cases
    }

    pub fn cases_mut(&mut self) -> &mut Vec<UnionCase> {
        &mut self.cases
    }
}

impl<I, C> From<I> for Union
where
    I: IntoIterator<Item = C>,
    C: Into<UnionCase>,
{
    fn from(value: I) -> Self {
        Self {
            cases: value.into_iter().map(|c| c.into()).collect(),
        }
    }
}
