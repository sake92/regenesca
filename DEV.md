

```shell

deder clean

deder exec -t test

deder exec -t run -m helloExample
deder exec -t run -m migrationExample


# for local dev/test
deder exec -t publishLocal



# RELEASE
VERSION="0.8.0"
git commit --allow-empty -am "Release $VERSION"
git tag -a $VERSION -m "Release $VERSION"
git push --atomic origin main $VERSION

```