# Evolution

`v2` is `v1` with a new field, `email`, after running Kompa. [deder-mima](https://sake92.github.io/deder-plugins/plugins/mima.html)
checks that it is binary compatible:

```sh
deder exec -t publishLocal -m v1            # to .repo/
deder exec -t mimaReportBinaryIssues -m v2
```

Delete a wither in `v2` to see it fail.
