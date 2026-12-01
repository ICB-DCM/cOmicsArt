## limma voom Design Choices

***
<div style="border: 2px solid #ffcf30; background-color: #fff0bf; padding: 10px; border-radius: 8px; font-size: 15px;">
<span style="font-size: 20px;">💡</span>  <strong>Tip:</strong> For more detailed information, please visit 
<a href="https://icb-dcm.github.io/cOmicsArt/interface-details/03-pre-processing.html" target="_blank" style="font-weight: bold;">this page</a>.
</div>
<br>

### What limma voom does

limma voom turns raw counts (e.g. RNA-seq) into **log2 counts per million** and estimates a **precision weight** for every value from the mean-variance trend of the data. The processed data you continue with are the log2 counts per million.

voom needs to know how your samples are grouped, so that it can estimate the variance within groups. You tell it with a **design formula**.

### Choosing the factors

Select one or more sample annotation columns. They are combined additively:

```R
~ factor_1 + factor_2
```

Choose the factors that explain systematic differences between your samples, for example `condition`, and, if present, `batch`. At least one factor is required.

### Include Intercept?

- **Yes** (default): `~ factor_1 + factor_2`. The first level of the first factor is the reference, and the other levels are modelled as differences to it.
- **No**: `~ 0 + factor_1 + factor_2`. Every level of the first factor gets its own mean.

For the voom transformation itself both give the same groups and nearly the same result. Keep the default unless you know you need the other form.

### Things to keep in mind

- Use limma voom on **raw counts**, not on data that are already normalized or log-transformed.
- Avoid factors with a level for (almost) every sample, and factors that describe the same grouping twice (e.g. `condition` and a column copied from it): the design can then not be fitted properly. voom's warnings show up in the console output below the summary.
