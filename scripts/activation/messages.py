"""One immediate, non-repeating Kit sequence per action. No project data in Kit."""
from html import escape

ASSETS = "https://raw.githubusercontent.com/monoscope-tech/monoscope-landing/7e02a65ca16cfb6ebb7752d26efc37cdc5b481e0/assets/email/onboarding-v2/"
APP = "https://app.monoscope.tech/"
MESSAGES = {
    "welcome": (
        "Welcome to Monoscope — connect your first repository",
        "Choose the GitHub repository that runs your app, then send one real request.",
        "Open your project and choose <strong>Connect GitHub</strong>. After you authorize GitHub, return to Monoscope and select the repository that runs your service. Linking it doesn’t change your code.",
        "Choose <strong>Use a coding agent</strong> to send a request from your machine. Prefer a pull request? Choose <strong>Let Monoscope set it up</strong> and review the changes before deploying.",
        "Connect my application", "repository.png", "Select the repository that runs your service."),
    "start": (
        "Pick up where you left off in Monoscope",
        "Start with one service and one local request.",
        "Open your project, choose <strong>Connect GitHub</strong> and select the repository that runs the service you want to monitor.",
        "Then copy the setup prompt into a trusted coding agent in your project folder. If you use another Git host, you can still send data with an SDK.",
        "Resume setup", "repository.png", "Choose a repository in Monoscope."),
    "choose": (
        "Choose the repository you want Monoscope to review",
        "GitHub is authorized. Select the repository that runs your service.",
        "You’ve authorized the GitHub App. In Monoscope, select the repository that runs your app to connect it to your project.",
        "If it’s missing, use the GitHub installation link in the picker to grant access. Then return to Monoscope and select the repository.",
        "Choose a repository", "repository.png", "The repository picker shows one selection button per repository."),
    "instrument": (
        "Get your first trace using your coding agent",
        "Try one request locally before you deploy.",
        "In your project, choose <strong>Use a coding agent</strong>. Copy the setup prompt into a trusted agent in the repository. It includes your ingestion key, so keep it private.",
        "Ask the agent to start the instrumented app and make a request. Look for <strong>Trace received</strong>. You can also ask Monoscope to prepare a setup pull request.",
        "Send a request", "first-request.jpg", "Three requests with their durations in the setup screen."),
    "review": (
        "Your integration is ready to review",
        "Open the setup pull request from your Monoscope project.",
        "Monoscope prepared a pull request to instrument your service. Open your project and choose <strong>Review setup PR</strong>. Check the OpenTelemetry configuration and required environment variables.",
        "After you merge and deploy, make a request to the service. In Explorer, expand the request to see its spans and related logs.",
        "Find the setup PR", "trace-inline.jpg", "An expanded request shows the spans and logs you can inspect after deployment."),
    "github": (
        "Connect GitHub to enable automatic fixes",
        "Your app has sent data. Link its source so Monoscope can propose fixes.",
        "Open your project, connect GitHub and select the repository that runs your service. Check the service mapping so Monoscope can find the code behind an error.",
        "With Auto Fix enabled, Monoscope can propose a change in a pull request. You decide whether to merge it.",
        "Link my repository", "repository.png", "Select the source repository for your service."),
    "explore": (
        "See what changed on your next pull request",
        "Your repository is connected and your app has sent data.",
        "Open a pull request to see its impact review. To ask for a <strong>Proof</strong> recording, comment <code>@monoscope prove it</code> on the PR.",
        "Once a service is mapped, <strong>Auto Fix</strong> can propose fixes for production issues. <strong>Auto Improve</strong> can suggest improvements based on traffic. To investigate from your coding agent, add the <strong>MCP</strong> server <code>https://app.monoscope.tech/api/v1/mcp</code> and sign in.",
        "Explore my data", "trace-inline.jpg", "Inspect a trace alongside related logs in Explorer."),
}


def email(stage):
    subject, preview, lead, tip, action, image, alt = MESSAGES[stage]
    src = ASSETS + image
    content = ('<p>Hi {{ subscriber.first_name | strip | default: &quot;there&quot; }},</p>'
               f'<p>{lead}</p><p><a href="{src}"><img width="600" src="{src}" alt="{escape(alt)}" '
               'style="display:block;width:100%;max-width:600px;height:auto;border:0"></a></p>'
               f'<p>{tip}</p><p><a href="{APP}"><strong>{action} →</strong></a></p>'
               '<p>Need help? Reply and tell us where you got stuck.</p><p>— The Monoscope Team</p>')
    return dict(subject="[···] " + subject, preview_text=preview, content=content)
