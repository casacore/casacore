// # tPath.cc: Test program for class Path
// # Copyright (C) 1993,1994,1995,1996,1998,1999,2000,2001,2002
// # Associated Universities, Inc. Washington DC, USA.
// #
// # This library is free software; you can redistribute it and/or modify it
// # under the terms of the GNU Library General Public License as published by
// # the Free Software Foundation; either version 2 of the License, or (at your
// # option) any later version.
// #
// # This library is distributed in the hope that it will be useful, but WITHOUT
// # ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
// # FITNESS FOR A PARTICULAR PURPOSE.  See the GNU Library General Public
// # License for more details.
// #
// # You should have received a copy of the GNU Library General Public License
// # along with this library; if not, write to the Free Software Foundation,
// # Inc., 675 Massachusetts Ave, Cambridge, MA 02139, USA.
// #
// # Correspondence concerning AIPS++ should be addressed as follows:
// #        Internet email: casa-feedback@nrao.edu.
// #        Postal address: AIPS++ Project Office
// #                        National Radio Astronomy Observatory
// #                        520 Edgemont Road
// #                        Charlottesville, VA 22903-2475 USA

#include <casacore/casa/OS/Path.h>
#include <casacore/casa/OS/EnvVar.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/Exceptions/Error.h>

#include <boost/test/unit_test.hpp>

#include <filesystem>
#include <optional>
#include <string>

#include <pwd.h>
#include <stdlib.h>
#include <unistd.h>

using casacore::Path;

namespace {

std::string getHome() {
  const char* home = std::getenv("HOME");
  BOOST_REQUIRE(home != nullptr);
  BOOST_REQUIRE(*home != '\0');
  return home;
}

struct UserInfo {
  std::string name;
  std::string home;  // home directory as returned by getpwnam (used for ~user)
};

UserInfo getUser() {
  const passwd* pw = getpwuid(getuid());
  BOOST_REQUIRE(pw != nullptr);
  return UserInfo{pw->pw_name, pw->pw_dir};
}

std::string getCurrentDir() { return std::filesystem::current_path().string(); }

/// Sets an environment variable for the lifetime of the object and restores
/// the previous state afterwards.
class ScopedEnv {
 public:
  ScopedEnv(const std::string& name, const std::string& value) : name_(name) {
    if (const char* old = std::getenv(name.c_str())) old_value_ = old;
    ::setenv(name.c_str(), value.c_str(), 1);
  }
  ~ScopedEnv() {
    if (old_value_)
      ::setenv(name_.c_str(), old_value_->c_str(), 1);
    else
      ::unsetenv(name_.c_str());
  }
  ScopedEnv(const ScopedEnv&) = delete;
  ScopedEnv& operator=(const ScopedEnv&) = delete;

 private:
  std::string name_;
  std::optional<std::string> old_value_;
};

void checkNames(const std::string& path, const std::string& expanded, const std::string& absolute) {
  BOOST_TEST_CONTEXT("path = " << path) {
    const Path test(path);
    BOOST_CHECK_EQUAL(test.originalName(), path);
    BOOST_CHECK_EQUAL(test.expandedName(), expanded);
    BOOST_CHECK_EQUAL(test.absoluteName(), absolute);
  }
}

void checkDirBase(const std::string& path, const std::string& dir, const std::string& base) {
  BOOST_TEST_CONTEXT("path = " << path) {
    const Path test(path);
    BOOST_CHECK_EQUAL(test.dirName(), dir);
    BOOST_CHECK_EQUAL(test.baseName(), base);
  }
}

}  // namespace

BOOST_AUTO_TEST_SUITE(path)

BOOST_AUTO_TEST_CASE(home_expansion) {
  const std::string home = getHome();
  checkNames("~", home, home);
  checkNames("$HOME", home, home);
  checkNames("/$HOME/", "/" + home + "/", home);
  checkNames("~/testx", home + "/testx", home + "/testx");
  checkNames("$HOME/testx", home + "/testx", home + "/testx");
}

BOOST_AUTO_TEST_CASE(user_expansion) {
  const UserInfo user = getUser();
  const std::string& uhome = user.home;
  checkNames("~" + user.name, uhome, uhome);
  checkNames("~" + user.name + "/test/test2", uhome + "/test/test2", uhome + "/test/test2");

  const ScopedEnv env_user("tPath_Env_User", "~" + user.name);
  checkNames("$tPath_Env_User/test", uhome + "/test", uhome + "/test");
  checkNames("${tPath_Env_User}/test", uhome + "/test", uhome + "/test");
}

BOOST_AUTO_TEST_CASE(environment_variables) {
  const std::string home = getHome();
  checkNames("/aa$HOME/test", "/aa" + home + "/test", "/aa" + home + "/test");
  checkNames("/aa${HOME}bb/test", "/aa" + home + "bb/test", "/aa" + home + "bb/test");
  checkNames("/aa${HOME}bb${HOME}cc/test", "/aa" + home + "bb" + home + "cc/test",
             "/aa" + home + "bb" + home + "cc/test");

  // A variable whose value contains another variable is expanded recursively.
  const ScopedEnv env_test1("tPath_Env_Test1", "$HOME");
  checkNames("$tPath_Env_Test1/$HOME", home + "/" + home, home + home);
}

BOOST_AUTO_TEST_CASE(recursive_environment_variable) {
  const ScopedEnv env1("tPath_Env_Rec1", "$tPath_Env_Rec2");
  const ScopedEnv env2("tPath_Env_Rec2", "$tPath_Env_Rec1");
  const Path test("$tPath_Env_Rec1");
  BOOST_CHECK_THROW(test.expandedName(), casacore::AipsError);
}

BOOST_AUTO_TEST_CASE(plain_names) {
  const std::string curr = getCurrentDir();
  const UserInfo user = getUser();
  checkNames("/testx", "/testx", "/testx");
  checkNames("testx", "testx", curr + "/testx");
  checkNames("/testx.", "/testx.", "/testx.");
  checkNames("testx.", "testx.", curr + "/testx.");
  checkNames("/.dotfile", "/.dotfile", "/.dotfile");
  checkNames(".dotfile", ".dotfile", curr + "/.dotfile");
  checkNames(user.name, user.name, curr + "/" + user.name);
}

BOOST_AUTO_TEST_CASE(resolved_name) {
  namespace fs = std::filesystem;
  const fs::path tmpdir = fs::current_path() / "tPath_tmpdir";
  fs::remove_all(tmpdir);
  fs::create_directories(tmpdir / "d1" / "d2");

  const std::string tp_dir = Path("tPath_tmpdir").absoluteName();
  BOOST_CHECK_EQUAL(Path("tPath_tmpdir//d1/../d1/.//d2/").resolvedName(), tp_dir + "/d1/d2");

  fs::remove_all(tmpdir);

  BOOST_CHECK_THROW(Path("/a/b").resolvedName(), casacore::AipsError);
}

BOOST_AUTO_TEST_CASE(copy_and_assignment) {
  const Path test1("~");
  const Path test2(test1);
  BOOST_CHECK_EQUAL(test1.originalName(), test2.originalName());
  BOOST_CHECK_EQUAL(test1.expandedName(), test2.expandedName());
  BOOST_CHECK_EQUAL(test1.absoluteName(), test2.absoluteName());

  Path test3("~/test");
  // Fill the cached expanded and absolute names before assigning.
  BOOST_CHECK(!test3.expandedName().empty());
  BOOST_CHECK(!test3.absoluteName().empty());
  test3 = test2;
  BOOST_CHECK_EQUAL(test3.originalName(), test2.originalName());
  BOOST_CHECK_EQUAL(test3.expandedName(), test2.expandedName());
  BOOST_CHECK_EQUAL(test3.absoluteName(), test2.absoluteName());

  // Self-assignment.
  const Path& test3ref(test3);
  test3 = test3ref;
  BOOST_CHECK_EQUAL(test3.originalName(), test2.originalName());
  BOOST_CHECK_EQUAL(test3.expandedName(), test2.expandedName());
  BOOST_CHECK_EQUAL(test3.absoluteName(), test2.absoluteName());
}

BOOST_AUTO_TEST_CASE(validity) {
  const Path double_slash("HOME//test");
  const Path empty("");
  const Path control_char("\033");
  BOOST_CHECK(!double_slash.isValid());
  BOOST_CHECK(empty.isValid());
  BOOST_CHECK(!control_char.isValid());
  BOOST_CHECK(!double_slash.isStrictlyPosix());
  BOOST_CHECK(empty.isStrictlyPosix());
  BOOST_CHECK(!control_char.isStrictlyPosix());

  const Path valid("$HOME/test");
  BOOST_CHECK(valid.isValid());
  BOOST_CHECK(valid.isStrictlyPosix());
  BOOST_CHECK_EQUAL(valid.length(), 10u);
  BOOST_CHECK_GT(valid.maxLength(), 0u);
}

BOOST_AUTO_TEST_CASE(dir_and_base_name) {
  const std::string home = getHome();
  checkDirBase(".", ".", ".");
  checkDirBase("..", ".", "..");
  checkDirBase("a", ".", "a");
  checkDirBase("a/", ".", "a");
  checkDirBase("/b", "/", "b");
  checkDirBase("/b/", "/", "b");
  checkDirBase("/", "/", "");
  checkDirBase("a/b", "a", "b");
  checkDirBase("a/b/", "a", "b");
  checkDirBase("~/test/test1", home + "/test", "test1");
  checkDirBase("/home/", "/", "home");
  checkDirBase("test/test1/..", "test/test1", "..");
  checkDirBase("harry", ".", "harry");
  checkDirBase("/home", "/", "home");
  checkDirBase("$HOME/test/ha./test", home + "/test/ha.", "test");
}

BOOST_AUTO_TEST_CASE(append) {
  Path tpath;
  BOOST_CHECK_EQUAL(tpath.originalName(), ".");
  tpath = Path("");
  BOOST_CHECK_EQUAL(tpath.originalName(), ".");
  tpath = Path("/");
  BOOST_CHECK_EQUAL(tpath.originalName(), "/");
  tpath.append("abc/");
  BOOST_CHECK_EQUAL(tpath.originalName(), "/abc/");
  tpath.append("/abc");
  BOOST_CHECK_EQUAL(tpath.originalName(), "/abc//abc");
  BOOST_CHECK_EQUAL(tpath.absoluteName(), "/abc/abc");
  tpath.append("abc");
  BOOST_CHECK_EQUAL(tpath.originalName(), "/abc//abc/abc");
  tpath.append("/abc");
  BOOST_CHECK_EQUAL(tpath.originalName(), "/abc//abc/abc/abc");
  BOOST_CHECK_EQUAL(tpath.absoluteName(), "/abc/abc/abc/abc");
}

BOOST_AUTO_TEST_CASE(strip_directory) {
  BOOST_CHECK_EQUAL(Path::stripDirectory("././abc", "././././abc/de"), "de/.");
  BOOST_CHECK_EQUAL(Path::stripDirectory("././abc", "././././abd/de"), "abc");
  BOOST_CHECK_EQUAL(Path::stripDirectory("abc", "abc/de"), "de/.");
  BOOST_CHECK_EQUAL(Path::stripDirectory("././abc/de/ef", "././././abc/de"), "././ef");
  BOOST_CHECK_EQUAL(Path::stripDirectory("abc/ef", "abc/de"), "./ef");
  BOOST_CHECK_EQUAL(Path::stripDirectory("ef", "de"), "./ef");
  BOOST_CHECK_EQUAL(Path::stripDirectory("$HOME/ef", "de"), "$HOME/ef");
  BOOST_CHECK_EQUAL(Path::stripDirectory("/de/abc/ab/ef", "/de/abc/de"), "./ab/ef");
  BOOST_CHECK_EQUAL(Path::stripDirectory("/de/abc/ab/ef", "/de/abc/ab"), "././ef");
}

BOOST_AUTO_TEST_CASE(add_directory) {
  BOOST_CHECK_EQUAL(Path::addDirectory("de/ab", "/ghi/a"), "de/ab");
  BOOST_CHECK_EQUAL(Path::addDirectory("./de/ab", "/ghi/a"), "/ghi/de/ab");
  BOOST_CHECK_EQUAL(Path::addDirectory("././de/ab", "/ghi/a"), "/ghi/a/de/ab");
}

// Regression test: a name ending in "/." refers to an ancestor of otherName.
// addDirectory must return the parent part of otherName, not the child suffix.
BOOST_AUTO_TEST_CASE(add_directory_parent_reference) {
  BOOST_CHECK_EQUAL(Path::addDirectory("SORTED_TABLE/.", "/tmp/compat.ms/SORTED_TABLE"),
                    "/tmp/compat.ms");
  BOOST_CHECK_EQUAL(Path::addDirectory("de/.", "abc/de"), "abc");
  BOOST_CHECK_EQUAL(Path::addDirectory("b/c/.", "/a/b/c"), "/a");
  // No match with the end of otherName: the name is returned unchanged.
  BOOST_CHECK_EQUAL(Path::addDirectory("xy/.", "abc/de"), "xy/.");
}

BOOST_AUTO_TEST_CASE(strip_add_directory_round_trip) {
  const std::string base = "/tmp/compat.ms";
  const std::string child = base + "/SORTED_TABLE";
  const std::string relative = Path::stripDirectory(base, child);
  BOOST_CHECK_EQUAL(relative, "SORTED_TABLE/.");
  BOOST_CHECK_EQUAL(Path::addDirectory(relative, child), base);

  // Sibling and nested children round-trip as well.
  const std::string sibling = "/tmp/other.ms";
  BOOST_CHECK_EQUAL(Path::addDirectory(Path::stripDirectory(sibling, child), child), sibling);
  const std::string nested = child + "/SUB";
  BOOST_CHECK_EQUAL(Path::addDirectory(Path::stripDirectory(nested, child), child), nested);
}

BOOST_AUTO_TEST_SUITE_END()
