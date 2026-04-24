# UFM2 — Local build & auto-deploy notes

This README documents how to build and run the UFM2 project locally, and it records the small, targeted modifications that were made to support local development and auto-deploy to Tomcat. Add this file to your GitHub repository so teammates can reproduce the environment and understand the changes.

## Goals
- Build the multi-module Maven project locally.
- Produce the UFMP WAR using the project's Ant build invoked from Maven.
- Automatically copy the produced WAR(s) into a local Tomcat `webapps` folder during the Maven `package` phase for local testing.
- Make logging initialization tolerant of missing external logback configuration (so Tomcat doesn't abort startup).

## What changed (summary)
The following, small edits were made to the codebase to enable reliable local builds and auto-deploy. All changes are kept minimal and reversible.

1. `ufm2.ear/pom.xml`
   - Added/used a property `tomcat.webapps.dir` (default: `C:/APPS/Ufmplus/apache-tomcat-7/webapps`). This is the destination for automatic copy of WAR files.
   - Fixed the compile-phase `maven-antrun-plugin` execution by replacing the deprecated `<tasks>` element with a `<target name="compile-ufmp">` block so the antrun plugin works with modern versions.
   - Added a package-phase `maven-antrun-plugin` execution that copies any WAR(s) from the Ant build output folder (`../ufmp/output/war`) into `${tomcat.webapps.dir}` using an Ant `<fileset>` (`includes="**/*.war"`). The copy uses `failonerror="false"` so a missing Tomcat path won't fail the Maven build.
   - Removed the earlier install-phase copy (explicit install-phase artifact copy was removed to avoid duplicate behavior).

2. `ufmp` build (Ant)
   - No structural changes to Ant. The Maven antrun now invokes the Ant target as before; the POM changes made the invocation compatible with newer plugin versions and made the package-phase copy robust.

3. Logging fallback
   - `UFMLogger.scala` was hardened to not abort startup when an external logback configuration is missing. It now tries:
     - external file path (if present)
     - classpath resource `conf/logback.xml` (fallback)
     - default Logback configuration (as last fallback)
   - A classpath fallback `conf/logback.xml` resource was added so Tomcat startup won't fail when a V:\ mounted/shared config isn't present.

4. Reverted / not present
   - Earlier UI redirect/index changes and the small extra screen added during experiments were later reverted per request; they are not present in the current state.

## How the auto-deploy works now
- The Maven `package` phase for module `ufm2.ear` runs a configured antrun plugin target which:
  1. Runs the Ant build (existing `buildufmp.xml`) to produce WAR(s) in `ufmp/output/war`.
  2. Copies any `*.war` from `ufmp/output/war` into the path configured by `tomcat.webapps.dir` (default in POM).
- The copy is non-fatal if the destination does not exist (the build will still succeed) — this keeps developer machines flexible.

## Recommended workflows (Windows PowerShell)
- Quick build + copy to a custom Tomcat path (override property):
```powershell
cd C:\APPS\Ufmplus\ws_25\261002
mvn -Dtomcat.webapps.dir="C:\APPS\Ufmplus\apache-tomcat-7.0.76\webapps" -DskipTests=true clean package
```
- If you prefer running tests (slower):
```powershell
mvn clean package
```
- If Tomcat is running and `autoDeploy` is true, copying a WAR into `webapps` should trigger hot-deploy (or at least deploy on next start).

## How to verify the WAR was produced and copied
- Check the Ant-produced WAR(s):
```powershell
Get-ChildItem -Path 'C:\APPS\Ufmplus\ws_25\261002\ufmp\output\war' -Filter '*.war' | Format-Table Name,FullName,Length,LastWriteTime -AutoSize
```
- Check the Tomcat webapps folder (match whatever `tomcat.webapps.dir` you used):
```powershell
Get-ChildItem -Path 'C:\APPS\Ufmplus\apache-tomcat-7.0.76\webapps' -Filter '*.war' | Format-Table Name,Length,LastWriteTime -AutoSize
```

## Common issues and debugging notes
- Encoding / compilation errors: Several Java source files in older modules contain non-UTF-8 encoded characters. If you see `unmappable character for encoding UTF-8` during compilation, either:
  - Configure the Maven compiler to use the correct file encoding (e.g., add `-Dfile.encoding=ISO-8859-1` or set `<project.build.sourceEncoding>` in the POM), or
  - Convert source files to UTF-8 (careful: may change characters that have business meaning).

- Failing tests in CI/local runs: Some unit tests expect environment-specific resources. Use `-DskipTests=true` for quick local iteration; investigate tests that rely on external data/resources for CI.

- Tomcat native (tcnative) mismatch: If Tomcat logs mention a tcnative DLL bitness mismatch (32-bit DLL on 64-bit JVM), remove or replace the `tcnative-1.dll` in Tomcat's bin/native or ensure your Java and native libs match.

- server.xml / Host settings: You usually don't need to change Tomcat's `conf/server.xml` for local auto-deploy. However, confirm your Host has `autoDeploy="true"` and `unpackWARs="true"` if you expect hot-deploy behaviour.

- External config references (e.g., V:\ paths): The app references environment-specific external files in some configs; if they don't exist locally the app may log warnings or fail. Provide local equivalents or update configs for local development.

## Files changed (explicit)
- `ufm2.ear/pom.xml` — antrun plugin target conversion and package-phase copy fileset; `tomcat.webapps.dir` property.
- `ufmp/src/.../UFMLogger.scala` — logging initialization made tolerant; added classpath fallback.
- `ufmp/src/main/resources/conf/logback.xml` — fallback logback configuration (classpath resource).

## Recommended PR / commit message
When you push these changes to GitHub, consider a single PR/commit that includes the POM edits and the logger fallback. Example commit message:

"Make local dev auto-deploy friendly: convert antrun tasks->target, add package-phase fileset copy of UFMP WARs to `${tomcat.webapps.dir}`, add logging fallback to avoid startup abort when external logback config is absent."

## Want me to include these modifications in the README in the repository?
- Done: this `README.md` file records the changes and the recommended commands.
- If you want me to: I can also update the default `tomcat.webapps.dir` value in `ufm2.ear/pom.xml` to match your team's canonical Tomcat path (for example `C:\APPS\Ufmplus\apache-tomcat-7.0.76\webapps`). I can prepare a short CONTRIBUTING.md with developer setup steps as well.

## Next steps I can take for you
- Update the POM default `tomcat.webapps.dir` to your canonical Tomcat path.
- Add a short `CONTRIBUTING.md` with environment setup (Java version, Tomcat path, recommended MAVEN command, how to run with tests etc.).
- Inspect `conf/server.xml` for your Tomcat installation and confirm the `Host` attributes if you want hot-deploy ensured.

If you'd like me to commit this `README.md` into the repository now, tell me and I'll add the file and push the change (or prepare the commit for you to push). If you want any wording changed or additional sections (e.g., architecture, module map, license), tell me what to add.