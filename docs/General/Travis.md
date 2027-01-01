# Setting up Travis Continuous Integration

> OBSOLETE: Travis became a pay-to-use service, and the Pharo community now uses GitHub Actions instead. To set up the continuous integration of your project, follow [the page on GitHub Actions](GithubActions.md). This page is only kept for the projects which still use Travis.

Your repository should have two extra hidden files: `.travis.yml` and `.smalltalk.ston`.
In addition, you may want to have a `.coveralls` configuration to support automatic coverage computation.

# `.travis.yml`
Here is a basic `.travis.yml` that configures Travis to create a matrix to run the tests of your project on both Linux and macOS and for both Pharo 14 and Pharo 13 64 bits.

```yaml
language: smalltalk
sudo: false

os:
  - linux
  - osx

smalltalk:
  - Pharo64-14
  - Pharo64-13
```

# `.smalltalk.ston`
`.smalltalk.ston` is the file where you specify the baseline to use for your project and the packages containing the tests (used to compute coverage).

```
SmalltalkCISpec {
  #loading : [
    SCIMetacelloLoadSpec {
      #baseline : 'EnlumineurFormatter',
      #directory : 'src',
      #platforms : [ #pharo ]
    }
  ],
  #testing : {
    #coverage : {
      #packages : [ 'EnlumineurFormatter-Tests' ]
    }
  }
}
```

# `.coveralls.yml`
If you have a Coveralls account, you can add a `.coveralls.yml` file with the Coveralls token of your project.

```yaml
service_name: travis-pro
repo_token: YOUR_COVERALLS_TOKEN
```
