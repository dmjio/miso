#import "AppDelegate.h"
#import "ViewController.h"
#import "TemplateProvider.h"
#import <Lynx/LynxConfig.h>
#import <Lynx/LynxEnv.h>
#import <LynxBase/LynxBaseEnv.h>

@implementation AppDelegate

- (BOOL)application:(UIApplication*)application
    didFinishLaunchingWithOptions:(NSDictionary*)launchOptions {
  // Lynx global setup: initialise the environment and register a template
  // provider (loads main.lynx.bundle from the app's Resource/ dir or a URL).
  LynxEnv* env = [LynxEnv sharedInstance];
#if DEBUG
  // Print the app's console output (console.log and friends, from both
  // threads) to the system log, as Android does to logcat; ../conformance-test.sh
  // reads it there. Lynx only does this when its DevTool is on, which needs the
  // LynxDevtool pod, so set its logging up again with every channel enabled.
  [[LynxBaseEnv sharedInstance] initialize:YES];
#endif
  LynxConfig* config = [[LynxConfig alloc] initWithProvider:[TemplateProvider new]];
  [env prepareConfig:config];

  self.window = [[UIWindow alloc] initWithFrame:[UIScreen mainScreen].bounds];
  self.window.rootViewController = [[ViewController alloc] init];
  [self.window makeKeyAndVisible];
  return YES;
}

@end
