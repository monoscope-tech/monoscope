require "rails"
require "action_controller/railtie"
require "active_record/railtie"

class Canary < Rails::Application
  config.eager_load = false
  config.secret_key_base = "canary"
  config.hosts.clear
  config.logger = Logger.new($stdout)
  routes.append do
    root "home#show"
    get "login" => "home#login"
  end
end

class Session < ActiveRecord::Base; end

class HomeController < ActionController::Base
  def show
    session = Session.find_by(id: cookies[:sid].to_s)
    return redirect_to "/login" unless session
    render html: "<title>Canary</title><main style=\"width:600px\"><h1>Orders</h1><p>Signed in as #{ERB::Util.h(session.name)}</p></main>".html_safe
  end

  def login = render(html: "<title>Sign in</title><main><h1>Sign in</h1></main>".html_safe)
end

Canary.initialize!
run Canary
